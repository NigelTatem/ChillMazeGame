(* STEADY! server — authoritative, multi-room, plain Unix sockets + select.

   Rooms: HOST (Hello with no code) creates a room and gets a shareable
   code; JOIN (Hello with a code) enters that room. Each room runs its own
   lobby/game independently.

   Per room: lobby (join/chars/ready), video upload + fan-out, START (seed
   + N only; everyone generates the maze locally), relaying cursors at
   30Hz, validating FINISH, opening gates, first-LOSS-wins, WIN when
   everyone finished, PAUSE on silent clients, disconnects.

     dune exec bin/server.exe -- [--port 7777]
*)

open Steady

type client = {
  conn : Net.conn;
  pid : int;
  mutable name : string;
  mutable chr : int option;
  mutable ready : bool;
  mutable vstatus : Protocol.video_status;
  mutable upload : Buffer.t option; (* in-flight upload *)
  mutable upload_meta : (string * int * string) option; (* fname, size, md5 *)
  mutable cursor : float * float;
  mutable finished : bool;
  mutable finish_time : float;
  mutable last_ping_emote : float;
}

type video = { v_fname : string; v_bytes : string; v_md5 : string }

type game = {
  maze : Maze.t;
  seed : int64;
  started_at : float; (* includes 2.1s countdown offset *)
  section_of : (int, int) Hashtbl.t; (* pid -> section *)
  gate_open : bool array;
  mutable paused : bool;
  mutable pause_retry : int;
}

type phase = Lobby | Playing of game

type room = {
  code : string;
  clients : (int, client) Hashtbl.t;
  videos : (int, video) Hashtbl.t;
  mutable phase : phase;
  mutable last_cursor_broadcast : float;
  (* skip-vote session for the prank video currently playing on clients;
     round = 0 means no video is in play (votes are dropped) *)
  mutable skip_round : int;
  mutable skip_voters : int list;
}

let rooms : (string, room) Hashtbl.t = Hashtbl.create 4

(* connections that haven't said Hello yet, so belong to no room *)
let pending : Net.conn list ref = ref []

let now () = Unix.gettimeofday ()
let log fmt = Printf.ksprintf (fun s -> Printf.printf "[server] %s\n%!" s) fmt

let iter_clients room f = Hashtbl.iter (fun _ c -> f c) room.clients
let broadcast room msg = iter_clients room (fun c -> Net.send c.conn msg)

let host_pid room = Hashtbl.fold (fun pid _ acc -> min pid acc) room.clients max_int

let lobby_snapshot room =
  let players =
    Hashtbl.fold
      (fun _ c acc ->
        { Protocol.pid = c.pid; pname = c.name; chr = c.chr; ready = c.ready; vstatus = c.vstatus }
        :: acc)
      room.clients []
    |> List.sort (fun a b -> compare a.Protocol.pid b.Protocol.pid)
  in
  Protocol.Lobby_state { players; host = host_pid room }

let broadcast_lobby room = broadcast room (lobby_snapshot room)

(* Fan a stored video out to one client in 64KB chunks. *)
let push_video_to conn ~owner (v : video) =
  Net.send conn (Protocol.Vid_meta { owner; fname = v.v_fname; size = String.length v.v_bytes; md5 = v.v_md5 });
  List.iter
    (fun chunk -> Net.send conn (Protocol.Vid_data { owner; data_b64 = chunk }))
    (Prank.chunks_of_bytes v.v_bytes);
  Net.send conn (Protocol.Vid_done { owner })

let uploads_in_flight room =
  Hashtbl.fold
    (fun _ c acc -> acc || (match c.vstatus with Protocol.Uploading _ -> true | _ -> false))
    room.clients false

let start_game room =
  let n = Hashtbl.length room.clients in
  let seed = Rng.fresh_seed () in
  let pids =
    Hashtbl.fold (fun pid _ acc -> pid :: acc) room.clients [] |> List.sort compare
  in
  let assignments = List.mapi (fun section pid -> (pid, section)) pids in
  let section_of = Hashtbl.create 4 in
  List.iter (fun (pid, s) -> Hashtbl.replace section_of pid s) assignments;
  let maze = Maze.generate ~seed ~n in
  iter_clients room (fun c ->
      c.finished <- false;
      c.finish_time <- 0.;
      c.cursor <- maze.sections.(Hashtbl.find section_of c.pid).spawn);
  let countdown = Game_state.countdown_step *. 3. in
  room.phase <-
    Playing
      { maze; seed; started_at = now () +. countdown; section_of;
        gate_open = Array.make (Array.length maze.gates) false;
        paused = false; pause_retry = 0 };
  room.skip_round <- 0;
  room.skip_voters <- [];
  broadcast room (Protocol.Start { seed; n; assignments });
  log "[%s] game start: seed=%Ld n=%d" room.code seed n

let end_round room =
  room.phase <- Lobby;
  iter_clients room (fun c -> c.ready <- false);
  broadcast_lobby room

let open_gates_for room g ~section =
  Array.iter
    (fun (gate : Maze.gate) ->
      if gate.opener = section && not g.gate_open.(gate.gid) then begin
        g.gate_open.(gate.gid) <- true;
        broadcast room (Protocol.Gate_open { gate = gate.gid; t = now () -. g.started_at })
      end)
    g.maze.gates

let check_win room g =
  let all = Hashtbl.fold (fun _ c acc -> acc && c.finished) room.clients true in
  if all && Hashtbl.length room.clients > 0 then begin
    let times =
      Hashtbl.fold (fun _ c acc -> (c.pid, c.finish_time) :: acc) room.clients []
      |> List.sort (fun a b -> compare (fst a) (fst b))
    in
    broadcast room (Protocol.Win { times; seed = g.seed });
    log "[%s] WIN" room.code;
    end_round room
  end

let pick_video_owner room ~culprit =
  let candidates =
    Hashtbl.fold (fun o _ acc -> if o = culprit then acc else o :: acc) room.videos []
  in
  match candidates with
  | [] -> (match Hashtbl.length room.videos with 0 -> None | _ -> Some culprit)
  | l -> Some (List.nth l (Rng.int (Rng.create (Rng.fresh_seed ())) (List.length l)))

let handle_finish room c g =
  if not c.finished then begin
    let section = Hashtbl.find g.section_of c.pid in
    (* server-side validation: last synced pos within 64px of the goal *)
    let gx, gy = g.maze.sections.(section).goal in
    let x, y = c.cursor in
    let d = sqrt (((x -. gx) ** 2.) +. ((y -. gy) ** 2.)) in
    if d <= 64. then begin
      c.finished <- true;
      c.finish_time <- now () -. g.started_at;
      broadcast room (Protocol.Finished { player = c.pid; time = c.finish_time });
      open_gates_for room g ~section;
      check_win room g
    end
  end

let handle_loss room c g (x, y) =
  ignore (x, y);
  (* first report wins; everything after the broadcast is ignored because the
     phase flips back to Lobby *)
  let t = now () -. g.started_at in
  let video_owner = pick_video_owner room ~culprit:c.pid in
  broadcast room (Protocol.Loss_all { culprit = c.pid; video_owner; t });
  log "[%s] LOSS: culprit=%d (%s)" room.code c.pid c.name;
  (* fresh skip-vote session: clients are about to start watching the prank *)
  room.skip_round <- room.skip_round + 1;
  room.skip_voters <- [];
  end_round room

(* One vote per player per round; majority (>half of connected players)
   ends the video for everyone via Skip_now. *)
let handle_vote_skip room c =
  if room.skip_round > 0 && not (List.mem c.pid room.skip_voters) then begin
    room.skip_voters <- c.pid :: room.skip_voters;
    let needed = (Hashtbl.length room.clients / 2) + 1 in
    let count = List.length room.skip_voters in
    broadcast room (Protocol.Skip_tally { count; needed });
    if count >= needed then begin
      broadcast room Protocol.Skip_now;
      room.skip_round <- 0 (* consumed: stray late votes this round are dropped *)
    end
  end

let handle_msg room c (msg : Protocol.msg) =
  match (msg, room.phase) with
  | Protocol.Hello _, _ -> () (* already admitted; ignore repeats *)
  | Protocol.Pick_char { chr }, Lobby ->
    let taken =
      Hashtbl.fold (fun _ o acc -> acc || (o.pid <> c.pid && o.chr = Some chr)) room.clients false
    in
    if (not taken) && chr >= 0 && chr < 4 then begin
      c.chr <- Some chr;
      c.ready <- false (* swap clears ready *)
    end;
    broadcast_lobby room
  | Protocol.Set_ready { ready }, Lobby ->
    c.ready <- ready;
    broadcast_lobby room
  | Protocol.Vid_meta { fname; size; md5; _ }, Lobby ->
    if size > Prank.max_bytes then
      Net.send c.conn (Protocol.Toast { error = true; text = "UPLOAD FAILED - OVER 20MB" })
    else begin
      c.upload <- Some (Buffer.create size);
      c.upload_meta <- Some (fname, size, md5);
      c.vstatus <- Protocol.Uploading 0;
      broadcast_lobby room
    end
  | Protocol.Vid_data { data_b64; _ }, Lobby ->
    (match (c.upload, c.upload_meta) with
    | Some buf, Some (_, size, _) ->
      (try Buffer.add_string buf (Protocol.b64_decode data_b64) with _ -> ());
      let pct = if size = 0 then 0 else min 99 (Buffer.length buf * 100 / size) in
      (match c.vstatus with
      | Protocol.Uploading old when pct / 10 <> old / 10 ->
        c.vstatus <- Protocol.Uploading pct;
        broadcast_lobby room
      | _ -> ())
    | _ -> ())
  | Protocol.Vid_done _, Lobby ->
    (match (c.upload, c.upload_meta) with
    | Some buf, Some (fname, size, md5) ->
      let bytes = Buffer.contents buf in
      c.upload <- None;
      c.upload_meta <- None;
      if String.length bytes = size && Prank.md5_hex bytes = md5 then begin
        Hashtbl.replace room.videos c.pid { v_fname = fname; v_bytes = bytes; v_md5 = md5 };
        c.vstatus <- Protocol.Has_video fname;
        Net.send c.conn (Protocol.Vid_ok { owner = c.pid });
        iter_clients room (fun o ->
            if o.pid <> c.pid then
              push_video_to o.conn ~owner:c.pid (Hashtbl.find room.videos c.pid));
        log "[%s] video from %d (%s): %s, %d bytes" room.code c.pid c.name fname size
      end
      else begin
        c.vstatus <- Protocol.No_video;
        Net.send c.conn
          (Protocol.Toast { error = true; text = "UPLOAD FAILED - CHECKSUM, FALLING BACK TO DEFAULT" })
      end;
      broadcast_lobby room
    | _ -> ())
  | Protocol.Request_start { rematch; _ }, Lobby ->
    if c.pid <> host_pid room then ()
    else if uploads_in_flight room then
      Net.send c.conn (Protocol.Toast { error = true; text = "HOLD ON - A VIDEO IS STILL UPLOADING" })
    else if
      (not rematch) && not (Hashtbl.fold (fun _ o acc -> acc && o.ready) room.clients true)
    then
      Net.send c.conn (Protocol.Toast { error = true; text = "START UNLOCKS WHEN EVERYONE IS READY" })
    else start_game room
  | Protocol.Request_lobby, Lobby -> if c.pid = host_pid room then broadcast room Protocol.To_lobby
  | Protocol.Vote_skip, Lobby -> handle_vote_skip room c
  | Protocol.Cursor { x; y }, Playing _ -> c.cursor <- (x, y)
  | Protocol.Finish, Playing g -> handle_finish room c g
  | Protocol.Key_get, Playing _ -> broadcast room (Protocol.Key_got { player = c.pid })
  | Protocol.Loss { x; y }, Playing g -> handle_loss room c g (x, y)
  | Protocol.Ping_emote { x; y }, Playing _ ->
    if now () -. c.last_ping_emote >= 1.0 then begin
      c.last_ping_emote <- now ();
      broadcast room (Protocol.Ping { player = c.pid; x; y })
    end
  | _ -> ()

let handle_disconnect room c =
  log "[%s] disconnect: %d (%s)" room.code c.pid c.name;
  Hashtbl.remove room.clients c.pid;
  Net.close c.conn;
  broadcast room (Protocol.Bye { player = c.pid });
  (match room.phase with
  | Playing g when Hashtbl.length room.clients > 0 ->
    (* mid-game leaver: their section counts as finished, gates auto-open *)
    (match Hashtbl.find_opt g.section_of c.pid with
    | Some section -> open_gates_for room g ~section
    | None -> ());
    check_win room g
  | Playing _ -> room.phase <- Lobby
  | Lobby -> ());
  if Hashtbl.length room.clients = 0 then begin
    Hashtbl.remove rooms room.code;
    log "[%s] room closed" room.code
  end
  else broadcast_lobby room

(* ---- admission: pending connections become room members on Hello ---- *)

let reject conn reason =
  Net.send conn (Protocol.Reject { reason });
  Net.flush conn;
  Net.close conn

let fresh_room_code () =
  let rng = Rng.create (Rng.fresh_seed ()) in
  let rec go () =
    let code = Theme.room_code rng in
    if Hashtbl.mem rooms code then go () else code
  in
  go ()

let normalize_code code =
  String.uppercase_ascii (String.trim code)

let admit_to room conn ~name =
  let pid = List.find (fun p -> not (Hashtbl.mem room.clients p)) [ 0; 1; 2; 3 ] in
  let c =
    { conn; pid; name = ""; chr = None; ready = false; vstatus = Protocol.No_video;
      upload = None; upload_meta = None; cursor = (0., 0.); finished = false;
      finish_time = 0.; last_ping_emote = 0. }
  in
  Hashtbl.replace room.clients pid c;
  c.name <- (if name = "" then Printf.sprintf "PLAYER%d" (c.pid + 1) else name);
  (* auto-claim the first free character so a fresh join is playable *)
  let taken ch = Hashtbl.fold (fun _ o acc -> acc || o.chr = Some ch) room.clients false in
  (match List.find_opt (fun ch -> not (taken ch)) [ 0; 1; 2; 3 ] with
  | Some ch -> c.chr <- Some ch
  | None -> ());
  Net.send c.conn (Protocol.Welcome { player_id = c.pid; room_code = room.code });
  (* late joiner catches up on already-shared videos *)
  Hashtbl.iter (fun owner v -> if owner <> c.pid then push_video_to c.conn ~owner v) room.videos;
  broadcast_lobby room;
  log "[%s] joined: pid %d (%s)" room.code c.pid c.name

let open_room code =
  let room =
    { code; clients = Hashtbl.create 4; videos = Hashtbl.create 4;
      phase = Lobby; last_cursor_broadcast = 0.; skip_round = 0; skip_voters = [] }
  in
  Hashtbl.replace rooms code room;
  log "[%s] room opened" code;
  room

let join_room room conn ~name =
  if Hashtbl.length room.clients >= 4 then reject conn "ROOM FULL (4/4) - SORRY!"
  else if (match room.phase with Playing _ -> true | Lobby -> false) then
    reject conn "MATCH IN PROGRESS - TRY AFTER THIS ROUND"
  else admit_to room conn ~name

let handle_hello conn ~name ~ver ~code ~create =
  if ver <> Protocol.version then reject conn "VERSION MISMATCH"
  else
    match code with
    | None -> admit_to (open_room (fresh_room_code ())) conn ~name
    | Some code -> (
      let code = normalize_code code in
      if code = "" || String.length code > 10 then
        reject conn "THAT CODE LOOKS WRONG - 1 TO 10 LETTERS"
      else
        match Hashtbl.find_opt rooms code with
        | Some room -> join_room room conn ~name
        | None ->
          (* create = pre-wired desktops hosting under their fixed code;
             whoever arrives first opens it, the rest pile in *)
          if create then admit_to (open_room code) conn ~name
          else reject conn "NO MAZE WITH THAT CODE - CHECK THE SPELLING")

let () =
  (Sys.set_signal Sys.sigpipe Sys.Signal_ignore [@alert "-unsafe_multidomain"]);
  let port = ref 7777 in
  let args = [ ("--port", Arg.Set_int port, "port (default 7777)") ] in
  Arg.parse args (fun _ -> ()) "steady server";
  let listen_fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt listen_fd Unix.SO_REUSEADDR true;
  Unix.bind listen_fd (Unix.ADDR_INET (Unix.inet_addr_any, !port));
  Unix.listen listen_fd 8;
  Unix.set_nonblock listen_fd;
  log "listening on port %d" !port;
  while true do
    let fds =
      listen_fd
      :: List.map (fun (conn : Net.conn) -> conn.Net.fd) !pending
      @ Hashtbl.fold
          (fun _ room acc -> Hashtbl.fold (fun _ c acc -> c.conn.Net.fd :: acc) room.clients acc)
          rooms []
    in
    (try ignore (Unix.select fds [] [] (1. /. 60.)) with Unix.Unix_error (Unix.EINTR, _, _) -> ());
    (* accept: park the socket until its Hello tells us host-or-join *)
    (try
       let fd, _ = Unix.accept listen_fd in
       pending := Net.of_fd fd :: !pending
     with Unix.Unix_error ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) -> ());
    (* pending: first Hello decides the room; anything else is ignored *)
    let still_pending = ref [] in
    List.iter
      (fun conn ->
        let msgs = Net.recv conn in
        let hello =
          List.find_map
            (function
              | Protocol.Hello { name; ver; code; create } -> Some (name, ver, code, create)
              | _ -> None)
            msgs
        in
        match hello with
        | Some (name, ver, code, create) -> handle_hello conn ~name ~ver ~code ~create
        | None -> if not conn.Net.closed then still_pending := conn :: !still_pending)
      !pending;
    pending := !still_pending;
    (* read *)
    Hashtbl.iter
      (fun _ room ->
        let dead = ref [] in
        iter_clients room (fun c ->
            List.iter (fun m -> handle_msg room c m) (Net.recv c.conn);
            if c.conn.Net.closed then dead := c :: !dead);
        List.iter (handle_disconnect room) !dead)
      (Hashtbl.copy rooms);
    (* game tick per room *)
    Hashtbl.iter
      (fun _ room ->
        match room.phase with
        | Playing g ->
          (* cursor fan-out at 30Hz *)
          if now () -. room.last_cursor_broadcast >= 1. /. 30. then begin
            room.last_cursor_broadcast <- now ();
            let cursors =
              Hashtbl.fold
                (fun _ c acc -> (c.pid, fst c.cursor, snd c.cursor) :: acc)
                room.clients []
            in
            broadcast room (Protocol.Cursors { cursors })
          end;
          (* freeze-for-all on silence > 600ms once the run is actually going *)
          if now () > g.started_at then begin
            let worst =
              Hashtbl.fold (fun _ c acc -> max acc (Net.silent_for c.conn)) room.clients 0.
            in
            if (not g.paused) && worst > Game_state.pause_silence then begin
              g.paused <- true;
              g.pause_retry <- g.pause_retry + 1;
              broadcast room (Protocol.Pause { retry = g.pause_retry })
            end
            else if g.paused && worst < Game_state.pause_silence /. 2. then begin
              g.paused <- false;
              broadcast room Protocol.Resume
            end
          end
        | Lobby -> ())
      rooms;
    Hashtbl.iter (fun _ room -> iter_clients room (fun c -> Net.flush c.conn)) rooms
  done
