(* STEADY! server — single authoritative room, plain Unix sockets + select.

   Responsibilities: lobby (join/chars/ready), video upload + fan-out,
   START (seed + N only; everyone generates the maze locally), relaying
   cursors at 30Hz, validating FINISH, opening gates, first-LOSS-wins,
   WIN when everyone finished, PAUSE on silent clients, disconnects.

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

let clients : (int, client) Hashtbl.t = Hashtbl.create 4
let videos : (int, video) Hashtbl.t = Hashtbl.create 4
let phase = ref Lobby
let room_code = Theme.room_code (Rng.create (Rng.fresh_seed ()))

let now () = Unix.gettimeofday ()
let log fmt = Printf.ksprintf (fun s -> Printf.printf "[server] %s\n%!" s) fmt

let iter_clients f = Hashtbl.iter (fun _ c -> f c) clients
let broadcast msg = iter_clients (fun c -> Net.send c.conn msg)

let host_pid () = Hashtbl.fold (fun pid _ acc -> min pid acc) clients max_int

let lobby_snapshot () =
  let players =
    Hashtbl.fold
      (fun _ c acc ->
        { Protocol.pid = c.pid; pname = c.name; chr = c.chr; ready = c.ready; vstatus = c.vstatus }
        :: acc)
      clients []
    |> List.sort (fun a b -> compare a.Protocol.pid b.Protocol.pid)
  in
  Protocol.Lobby_state { players; host = host_pid () }

let broadcast_lobby () = broadcast (lobby_snapshot ())

(* Fan a stored video out to one client in 64KB chunks. *)
let push_video_to conn ~owner (v : video) =
  Net.send conn (Protocol.Vid_meta { owner; fname = v.v_fname; size = String.length v.v_bytes; md5 = v.v_md5 });
  List.iter
    (fun chunk -> Net.send conn (Protocol.Vid_data { owner; data_b64 = chunk }))
    (Prank.chunks_of_bytes v.v_bytes);
  Net.send conn (Protocol.Vid_done { owner })

let uploads_in_flight () =
  Hashtbl.fold
    (fun _ c acc -> acc || (match c.vstatus with Protocol.Uploading _ -> true | _ -> false))
    clients false

let start_game () =
  let n = Hashtbl.length clients in
  let seed = Rng.fresh_seed () in
  let pids =
    Hashtbl.fold (fun pid _ acc -> pid :: acc) clients [] |> List.sort compare
  in
  let assignments = List.mapi (fun section pid -> (pid, section)) pids in
  let section_of = Hashtbl.create 4 in
  List.iter (fun (pid, s) -> Hashtbl.replace section_of pid s) assignments;
  let maze = Maze.generate ~seed ~n in
  iter_clients (fun c ->
      c.finished <- false;
      c.finish_time <- 0.;
      c.cursor <- maze.sections.(Hashtbl.find section_of c.pid).spawn);
  let countdown = Game_state.countdown_step *. 3. in
  phase :=
    Playing
      { maze; seed; started_at = now () +. countdown; section_of;
        gate_open = Array.make (Array.length maze.gates) false;
        paused = false; pause_retry = 0 };
  broadcast (Protocol.Start { seed; n; assignments });
  log "game start: seed=%Ld n=%d" seed n

let end_round () =
  phase := Lobby;
  iter_clients (fun c -> c.ready <- false);
  broadcast_lobby ()

let open_gates_for g ~section =
  Array.iter
    (fun (gate : Maze.gate) ->
      if gate.opener = section && not g.gate_open.(gate.gid) then begin
        g.gate_open.(gate.gid) <- true;
        broadcast (Protocol.Gate_open { gate = gate.gid; t = now () -. g.started_at })
      end)
    g.maze.gates

let check_win g =
  let all = Hashtbl.fold (fun _ c acc -> acc && c.finished) clients true in
  if all && Hashtbl.length clients > 0 then begin
    let times =
      Hashtbl.fold (fun _ c acc -> (c.pid, c.finish_time) :: acc) clients []
      |> List.sort (fun a b -> compare (fst a) (fst b))
    in
    broadcast (Protocol.Win { times; seed = g.seed });
    log "WIN";
    end_round ()
  end

let pick_video_owner ~culprit =
  let candidates = Hashtbl.fold (fun o _ acc -> if o = culprit then acc else o :: acc) videos [] in
  match candidates with
  | [] -> (match Hashtbl.length videos with 0 -> None | _ -> Some culprit)
  | l -> Some (List.nth l (Rng.int (Rng.create (Rng.fresh_seed ())) (List.length l)))

let handle_finish c g =
  if not c.finished then begin
    let section = Hashtbl.find g.section_of c.pid in
    (* server-side validation: last synced pos within 64px of the goal *)
    let gx, gy = g.maze.sections.(section).goal in
    let x, y = c.cursor in
    let d = sqrt (((x -. gx) ** 2.) +. ((y -. gy) ** 2.)) in
    if d <= 64. then begin
      c.finished <- true;
      c.finish_time <- now () -. g.started_at;
      broadcast (Protocol.Finished { player = c.pid; time = c.finish_time });
      open_gates_for g ~section;
      check_win g
    end
  end

let handle_loss c g (x, y) =
  ignore (x, y);
  (* first report wins; everything after the broadcast is ignored because the
     phase flips back to Lobby *)
  let t = now () -. g.started_at in
  let video_owner = pick_video_owner ~culprit:c.pid in
  broadcast (Protocol.Loss_all { culprit = c.pid; video_owner; t });
  log "LOSS: culprit=%d (%s)" c.pid c.name;
  end_round ()

let handle_msg c (msg : Protocol.msg) =
  match (msg, !phase) with
  | Protocol.Hello { name; ver }, _ ->
    if ver <> Protocol.version then
      Net.send c.conn (Protocol.Reject { reason = "VERSION MISMATCH" })
    else begin
      c.name <- (if name = "" then Printf.sprintf "PLAYER%d" (c.pid + 1) else name);
      (* auto-claim the first free character so a fresh join is playable *)
      let taken ch = Hashtbl.fold (fun _ o acc -> acc || o.chr = Some ch) clients false in
      (match List.find_opt (fun ch -> not (taken ch)) [ 0; 1; 2; 3 ] with
      | Some ch -> c.chr <- Some ch
      | None -> ());
      Net.send c.conn (Protocol.Welcome { player_id = c.pid; room_code });
      (* late joiner catches up on already-shared videos *)
      Hashtbl.iter (fun owner v -> if owner <> c.pid then push_video_to c.conn ~owner v) videos;
      broadcast_lobby ()
    end
  | Protocol.Pick_char { chr }, Lobby ->
    let taken = Hashtbl.fold (fun _ o acc -> acc || (o.pid <> c.pid && o.chr = Some chr)) clients false in
    if (not taken) && chr >= 0 && chr < 4 then begin
      c.chr <- Some chr;
      c.ready <- false (* swap clears ready *)
    end;
    broadcast_lobby ()
  | Protocol.Set_ready { ready }, Lobby ->
    c.ready <- ready;
    broadcast_lobby ()
  | Protocol.Vid_meta { fname; size; md5; _ }, Lobby ->
    if size > Prank.max_bytes then
      Net.send c.conn (Protocol.Toast { error = true; text = "UPLOAD FAILED - OVER 20MB" })
    else begin
      c.upload <- Some (Buffer.create size);
      c.upload_meta <- Some (fname, size, md5);
      c.vstatus <- Protocol.Uploading 0;
      broadcast_lobby ()
    end
  | Protocol.Vid_data { data_b64; _ }, Lobby ->
    (match (c.upload, c.upload_meta) with
    | Some buf, Some (_, size, _) ->
      (try Buffer.add_string buf (Protocol.b64_decode data_b64) with _ -> ());
      let pct = if size = 0 then 0 else min 99 (Buffer.length buf * 100 / size) in
      (match c.vstatus with
      | Protocol.Uploading old when pct / 10 <> old / 10 ->
        c.vstatus <- Protocol.Uploading pct;
        broadcast_lobby ()
      | _ -> ())
    | _ -> ())
  | Protocol.Vid_done _, Lobby ->
    (match (c.upload, c.upload_meta) with
    | Some buf, Some (fname, size, md5) ->
      let bytes = Buffer.contents buf in
      c.upload <- None;
      c.upload_meta <- None;
      if String.length bytes = size && Prank.md5_hex bytes = md5 then begin
        Hashtbl.replace videos c.pid { v_fname = fname; v_bytes = bytes; v_md5 = md5 };
        c.vstatus <- Protocol.Has_video fname;
        Net.send c.conn (Protocol.Vid_ok { owner = c.pid });
        iter_clients (fun o ->
            if o.pid <> c.pid then push_video_to o.conn ~owner:c.pid (Hashtbl.find videos c.pid));
        log "video from %d (%s): %s, %d bytes" c.pid c.name fname size
      end
      else begin
        c.vstatus <- Protocol.No_video;
        Net.send c.conn
          (Protocol.Toast { error = true; text = "UPLOAD FAILED - CHECKSUM, FALLING BACK TO DEFAULT" })
      end;
      broadcast_lobby ()
    | _ -> ())
  | Protocol.Request_start { rematch; _ }, Lobby ->
    if c.pid <> host_pid () then ()
    else if uploads_in_flight () then
      Net.send c.conn (Protocol.Toast { error = true; text = "HOLD ON - A VIDEO IS STILL UPLOADING" })
    else if (not rematch) && not (Hashtbl.fold (fun _ o acc -> acc && o.ready) clients true) then
      Net.send c.conn (Protocol.Toast { error = true; text = "START UNLOCKS WHEN EVERYONE IS READY" })
    else start_game ()
  | Protocol.Request_lobby, Lobby -> if c.pid = host_pid () then broadcast Protocol.To_lobby
  | Protocol.Cursor { x; y }, Playing _ -> c.cursor <- (x, y)
  | Protocol.Finish, Playing g -> handle_finish c g
  | Protocol.Loss { x; y }, Playing g -> handle_loss c g (x, y)
  | Protocol.Ping_emote { x; y }, Playing _ ->
    if now () -. c.last_ping_emote >= 1.0 then begin
      c.last_ping_emote <- now ();
      broadcast (Protocol.Ping { player = c.pid; x; y })
    end
  | _ -> ()

let handle_disconnect c =
  log "disconnect: %d (%s)" c.pid c.name;
  Hashtbl.remove clients c.pid;
  Net.close c.conn;
  broadcast (Protocol.Bye { player = c.pid });
  (match !phase with
  | Playing g when Hashtbl.length clients > 0 ->
    (* mid-game leaver: their section counts as finished, gates auto-open *)
    (match Hashtbl.find_opt g.section_of c.pid with
    | Some section -> open_gates_for g ~section
    | None -> ());
    check_win g
  | Playing _ -> phase := Lobby
  | Lobby -> ());
  if Hashtbl.length clients > 0 then broadcast_lobby ()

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
  log "listening on port %d - room code %s" !port room_code;
  let last_cursor_broadcast = ref 0. in
  while true do
    let fds = listen_fd :: Hashtbl.fold (fun _ c acc -> c.conn.Net.fd :: acc) clients [] in
    (try ignore (Unix.select fds [] [] (1. /. 60.)) with Unix.Unix_error (Unix.EINTR, _, _) -> ());
    (* accept *)
    (try
       let fd, _ = Unix.accept listen_fd in
       let conn = Net.of_fd fd in
       if Hashtbl.length clients >= 4 then begin
         Net.send conn (Protocol.Reject { reason = "ROOM FULL (4/4) - SORRY!" });
         Net.flush conn;
         Net.close conn
       end
       else if (match !phase with Playing _ -> true | Lobby -> false) then begin
         Net.send conn (Protocol.Reject { reason = "MATCH IN PROGRESS - TRY AFTER THIS ROUND" });
         Net.flush conn;
         Net.close conn
       end
       else begin
         let pid =
           List.find (fun p -> not (Hashtbl.mem clients p)) [ 0; 1; 2; 3 ]
         in
         Hashtbl.replace clients pid
           { conn; pid; name = ""; chr = None; ready = false; vstatus = Protocol.No_video;
             upload = None; upload_meta = None; cursor = (0., 0.); finished = false;
             finish_time = 0.; last_ping_emote = 0. };
         log "connect: pid %d" pid
       end
     with Unix.Unix_error ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) -> ());
    (* read *)
    let dead = ref [] in
    iter_clients (fun c ->
        List.iter (fun m -> handle_msg c m) (Net.recv c.conn);
        if c.conn.Net.closed then dead := c :: !dead);
    List.iter handle_disconnect !dead;
    (* game tick *)
    (match !phase with
    | Playing g ->
      (* cursor fan-out at 30Hz *)
      if now () -. !last_cursor_broadcast >= 1. /. 30. then begin
        last_cursor_broadcast := now ();
        let cursors =
          Hashtbl.fold (fun _ c acc -> (c.pid, fst c.cursor, snd c.cursor) :: acc) clients []
        in
        broadcast (Protocol.Cursors { cursors })
      end;
      (* freeze-for-all on silence > 600ms once the run is actually going *)
      if now () > g.started_at then begin
        let worst =
          Hashtbl.fold (fun _ c acc -> max acc (Net.silent_for c.conn)) clients 0.
        in
        if (not g.paused) && worst > Game_state.pause_silence then begin
          g.paused <- true;
          g.pause_retry <- g.pause_retry + 1;
          broadcast (Protocol.Pause { retry = g.pause_retry })
        end
        else if g.paused && worst < Game_state.pause_silence /. 2. then begin
          g.paused <- false;
          broadcast Protocol.Resume
        end
      end
    | Lobby -> ());
    iter_clients (fun c -> Net.flush c.conn)
  done
