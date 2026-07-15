(* STEADY! client — one single-threaded loop, per the Graphics constraint:
   poll input -> drain network (non-blocking) -> step physics (fixed 60Hz
   accumulator) -> draw. No blocking reads in the render loop.

     dune exec bin/client.exe -- [--offline] [--host H] [--port P] [--name N]
     dune exec bin/client.exe -- --smoke   (draw every screen once and exit)

   Offline (--offline or when no server is reachable): HOST MAZE starts a
   solo run directly — title -> countdown -> maze -> win/loss -> title. This
   is build-order slice 1 and must always keep working. *)

open Steady

let tick = Physics.tick_dt

(* ---------------- model ---------------- *)

type game = {
  maze : Maze.t;
  seed : int64;
  n : int;
  my_section : int;
  chr_of_section : int array;
  name_of_section : string array;
  pid_of_section : int array;
  mutable cursor : Physics.cursor;
  mutable engaged : bool; (* cursor pinned to spawn until the mouse comes to it *)
  mutable key_got : bool; (* my key pickup; others' are cosmetic *)
  mutable last_key_hint : float;
  mutable clutch : float; (* smallest wall clearance survived, px *)
  mutable trail : (float * float) list;
  mutable last_trail : float;
  gate_open : bool array;
  opened_at : float array;
  mutable remote : (int * float * float) list; (* section, x, y — cosmetic *)
  finished : bool array; (* per section *)
  finish_times : float array;
  mutable started_at : float; (* local clock at GO *)
  mutable banner : (string * float) option;
  mutable pings : (float * float * float) list; (* x, y, at *)
  mutable paused : int option; (* Some retry *)
  mutable last_cursor_send : float;
  mutable last_ping : float;
  mutable loss : (int * int option * float) option; (* culprit section, video owner pid, t *)
  mutable win_times : (int * float) list option;
  mutable confetti : (float * float * float * float * int * int) list; (* x,y,vx,vy,chr,kind *)
}

type conn_state = Offline | Online of Net.conn

type model = {
  mutable screen : Game_state.screen;
  mutable conn : conn_state;
  mutable name : string;
  mutable code_input : string; (* room code typed on the title screen (JOIN) *)
  mutable focus_code : bool;
  mutable status : string;
  mutable my_pid : int;
  mutable room_code : string; (* the room we're actually in, from Welcome *)
  mutable players : Protocol.player_info list;
  mutable host : int;
  mutable toast : (string * bool * float) option;
  mutable game : game option;
  prank : Prank.store;
  mutable prank_input : string;
  mutable upload_chunks : string list; (* pending b64 chunks (online dribble) *)
  mutable upload_total : int;
  (* video receive assembly: owner -> buffer + meta *)
  vid_rx : (int, Buffer.t * string * int * string) Hashtbl.t;
  mutable last_button : bool;
  (* live lobby cursors: OTHER players' latest mouse (pid, x, y), plus our own
     send throttle so we don't spam an unchanged position *)
  mutable lobby_cursors : (int * float * float) list;
  mutable last_lobby_send : float;
  mutable last_lobby_mouse : int * int;
}

let m =
  { screen = Game_state.Title; conn = Offline; name = ""; code_input = "";
    focus_code = false; status = ""; my_pid = 0; room_code = ""; players = [];
    host = 0; toast = None; game = None; prank = Prank.create_store (); prank_input = "";
    upload_chunks = []; upload_total = 0; vid_rx = Hashtbl.create 2; last_button = false;
    lobby_cursors = []; last_lobby_send = 0.; last_lobby_mouse = (-1, -1) }

let now () = Unix.gettimeofday ()
let toast ?(error = false) text = m.toast <- Some (text, error, now ())

let host_arg = ref "127.0.0.1"
let port_arg = ref 7777
let offline_arg = ref false
let smoke_arg = ref false
let at_arg = ref "" (* "x,y" window position — handy on WM-less displays *)

(* fixed room for pre-wired demo desktops: pre-fills the JOIN field, and
   HOST creates/enters this exact code instead of a random one *)
let room_arg = ref ""

let online () = match m.conn with Online c when not c.Net.closed -> Some c | _ -> None
let send msg = match online () with Some c -> Net.send c msg | None -> ()
let is_host () = match m.conn with Offline -> true | Online _ -> m.my_pid = m.host

let my_player () = List.find_opt (fun (p : Protocol.player_info) -> p.pid = m.my_pid) m.players

(* ---------------- game setup ---------------- *)

(* (Re)build the single-player roster, preserving any character pick / ready
   state from a previous call so uploading a video doesn't reset them. *)
let synth_offline_players () =
  let prev = List.find_opt (fun (p : Protocol.player_info) -> p.pid = 0) m.players in
  let chr = match prev with Some p -> Option.value p.chr ~default:0 | None -> 0 in
  let ready = match prev with Some p -> p.ready | None -> true in
  m.players <-
    [ { Protocol.pid = 0;
        pname = (if m.name = "" then "PLAYER" else m.name);
        chr = Some chr; ready;
        vstatus =
          (match Hashtbl.find_opt m.prank 0 with
          | Some v -> Protocol.Has_video v.Prank.fname
          | None -> Protocol.No_video) } ];
  m.host <- 0;
  m.my_pid <- 0

let new_game ~seed ~n ~assignments =
  let maze = Maze.generate ~seed ~n in
  let pid_of_section = Array.make n 0 in
  let chr_of_section = Array.init n (fun i -> i) in
  let name_of_section = Array.init n (fun i -> (Theme.character i).cname) in
  let my_section = ref 0 in
  List.iter
    (fun (pid, section) ->
      pid_of_section.(section) <- pid;
      if pid = m.my_pid then my_section := section;
      match List.find_opt (fun (p : Protocol.player_info) -> p.pid = pid) m.players with
      | Some p ->
        let chr = Option.value p.chr ~default:section in
        chr_of_section.(section) <- chr;
        (* banners/quips/gates address the player by their nickname; the
           character name is only the fallback for unnamed players *)
        name_of_section.(section) <-
          (if p.pname = "" then (Theme.character chr).cname else p.pname)
      | None -> ())
    assignments;
  let g =
    { maze; seed; n; my_section = !my_section; chr_of_section; name_of_section; pid_of_section;
      cursor = Physics.at maze.sections.(!my_section).spawn;
      engaged = false; key_got = false; last_key_hint = 0.; clutch = infinity;
      trail = []; last_trail = 0.;
      gate_open = Array.make (Array.length maze.gates) false;
      opened_at = Array.make (Array.length maze.gates) 0.;
      remote = []; finished = Array.make n false; finish_times = Array.make n 0.;
      started_at = 0.; banner = None; pings = []; paused = None; last_cursor_send = 0.;
      last_ping = 0.; loss = None; win_times = None; confetti = [] }
  in
  m.game <- Some g;
  m.screen <- Game_state.Countdown (now ())

(* Offline HOST MAZE opens a solo lobby (character pick + prank setup) rather
   than jumping straight into the maze — otherwise solo players never get the
   chance to arm a video. *)
let start_offline () =
  if m.name = "" then m.name <- "PLAYER";
  synth_offline_players ();
  m.room_code <- "SOLO-01";
  m.screen <- Game_state.Lobby

let start_offline_game () =
  synth_offline_players ();
  new_game ~seed:(Rng.fresh_seed ()) ~n:1 ~assignments:[ (0, 0) ]

let section_of_pid g pid =
  let r = ref None in
  Array.iteri (fun s p -> if p = pid then r := Some s) g.pid_of_section;
  !r

(* ---------------- networking ---------------- *)

(* code = None hosts a fresh room; Some code joins a friend's room;
   create makes Some code open the room if it doesn't exist yet *)
let connect_to_server ~code ~create =
  match online () with
  | Some _ -> true
  | None -> (
    try
      if m.name = "" then m.name <- "PLAYER";
      let c = Net.connect ~host:!host_arg ~port:!port_arg in
      m.conn <- Online c;
      Net.send c (Protocol.Hello { name = m.name; ver = Protocol.version; code; create });
      true
    with _ ->
      m.status <- Printf.sprintf "COULD NOT REACH SERVER %s:%d" !host_arg !port_arg;
      false)

let open_gates_of_section g section =
  Array.iter
    (fun (gate : Maze.gate) ->
      if gate.opener = section && not g.gate_open.(gate.gid) then begin
        g.gate_open.(gate.gid) <- true;
        g.opened_at.(gate.gid) <- now ()
      end)
    g.maze.gates

let handle_finished g ~section ~time =
  if not g.finished.(section) then begin
    g.finished.(section) <- true;
    g.finish_times.(section) <- time;
    open_gates_of_section g section;
    (* banner: {NAME} MADE IT! - {NAME2}, YOUR GATE IS OPEN *)
    let gate_target =
      Array.fold_left
        (fun acc (gate : Maze.gate) ->
          if gate.opener = section then Some g.name_of_section.(gate.owner) else acc)
        None g.maze.gates
    in
    let base = Printf.sprintf "%s MADE IT!" g.name_of_section.(section) in
    let text =
      match gate_target with
      | Some n2 -> Printf.sprintf "%s - %s, YOUR GATE IS OPEN" base n2
      | None -> base
    in
    g.banner <- Some (text, now ())
  end

(* Confetti rains from above the screen and wraps, in all player colors and
   three shapes; stepped by the fixed-tick loop while the win screen shows. *)
let make_confetti g =
  let rng = Rng.create g.seed in
  List.init 64 (fun _ ->
      ( float_of_int (Rng.int rng Theme.screen_w),
        float_of_int (Theme.screen_h + Rng.int rng 400),
        float_of_int (Rng.int rng 41 - 20),
        -.(60. +. float_of_int (Rng.int rng 61)),
        g.chr_of_section.(Rng.int rng g.n),
        Rng.int rng 3 ))

let step_confetti g =
  g.confetti <-
    List.map
      (fun (x, y, vx, vy, chr, kind) ->
        let y = y +. (vy *. tick) in
        let x = x +. (vx *. tick) in
        if y < -20. then (x, float_of_int (Theme.screen_h + 20), vx, vy, chr, kind)
        else (x, y, vx, vy, chr, kind))
      g.confetti

let handle_msg (msg : Protocol.msg) =
  match msg with
  | Protocol.Welcome { player_id; room_code } ->
    m.my_pid <- player_id;
    m.room_code <- room_code;
    m.screen <- Game_state.Lobby
  | Protocol.Reject { reason } ->
    m.status <- reason;
    toast ~error:true reason;
    (match m.conn with Online c -> Net.close c | Offline -> ());
    m.conn <- Offline;
    m.screen <- Game_state.Title
  | Protocol.Lobby_state { players; host } ->
    m.players <- players;
    m.host <- host
  | Protocol.Lobby_cursors { cursors } ->
    (* keep only the other players; ours is drawn from the live pointer *)
    m.lobby_cursors <- List.filter (fun (pid, _, _) -> pid <> m.my_pid) cursors
  | Protocol.Toast { error; text } -> toast ~error text
  | Protocol.Vid_meta { owner; fname; size; md5 } ->
    Hashtbl.replace m.vid_rx owner (Buffer.create size, fname, size, md5)
  | Protocol.Vid_data { owner; data_b64 } ->
    (match Hashtbl.find_opt m.vid_rx owner with
    | Some (buf, _, _, _) -> ( try Buffer.add_string buf (Protocol.b64_decode data_b64) with _ -> ())
    | None -> ())
  | Protocol.Vid_done { owner } ->
    (match Hashtbl.find_opt m.vid_rx owner with
    | Some (buf, fname, size, md5) ->
      Hashtbl.remove m.vid_rx owner;
      let bytes = Buffer.contents buf in
      if String.length bytes = size && Prank.md5_hex bytes = md5 then begin
        Prank.store_video m.prank ~owner ~fname bytes;
        send (Protocol.Vid_ok { owner })
      end
    | None -> ())
  | Protocol.Vid_ok _ -> ()
  | Protocol.Start { seed; n; assignments } -> new_game ~seed ~n ~assignments
  | Protocol.Cursors { cursors } ->
    (match m.game with
    | Some g ->
      g.remote <-
        List.filter_map
          (fun (pid, x, y) ->
            if pid = m.my_pid then None
            else Option.map (fun s -> (s, x, y)) (section_of_pid g pid))
          cursors
    | None -> ())
  | Protocol.Finished { player; time } ->
    (match m.game with
    | Some g -> (
      match section_of_pid g player with
      | Some section -> handle_finished g ~section ~time
      | None -> ())
    | None -> ())
  | Protocol.Gate_open { gate; _ } ->
    (match m.game with
    | Some g ->
      if not g.gate_open.(gate) then begin
        g.gate_open.(gate) <- true;
        g.opened_at.(gate) <- now ()
      end
    | None -> ())
  | Protocol.Loss_all { culprit; video_owner; t } ->
    (match m.game with
    | Some g ->
      let section = Option.value (section_of_pid g culprit) ~default:0 in
      g.loss <- Some (section, video_owner, t);
      m.screen <- Game_state.Loss_slam (now ())
    | None -> ())
  | Protocol.Win { times; _ } ->
    (match m.game with
    | Some g ->
      g.win_times <- Some times;
      g.confetti <- make_confetti g;
      m.screen <- Game_state.Win_screen
    | None -> ())
  | Protocol.Ping { player; x; y } ->
    (match m.game with
    | Some g when player <> m.my_pid -> g.pings <- (x, y, now ()) :: g.pings
    | _ -> ())
  | Protocol.To_lobby ->
    (* only meaningful on end screens; never yank someone out of a maze *)
    (match m.screen with
    | Game_state.Win_screen | Game_state.Blame_report ->
      m.game <- None;
      m.screen <- Game_state.Lobby
    | _ -> ())
  | Protocol.Pause { retry } ->
    (match m.game with Some g -> g.paused <- Some retry | None -> ())
  | Protocol.Resume -> ( match m.game with Some g -> g.paused <- None | None -> ())
  | Protocol.Bye { player } ->
    toast (Printf.sprintf "PLAYER %d LEFT THE MAZE - THEIR GATES AUTO-OPEN" (player + 1));
    (match m.game with
    | Some g -> (
      match section_of_pid g player with
      | Some s -> g.finished.(s) <- true (* section goes dormant *)
      | None -> ())
    | None -> ())
  | _ -> ()

let drain_network () =
  match online () with
  | Some c ->
    List.iter handle_msg (Net.recv c);
    (* dribble pending upload chunks: 4 x 64KB per frame *)
    if m.upload_chunks <> [] then begin
      let rec send_n n =
        if n > 0 then
          match m.upload_chunks with
          | [] -> ()
          | chunk :: rest ->
            Net.send c (Protocol.Vid_data { owner = m.my_pid; data_b64 = chunk });
            m.upload_chunks <- rest;
            send_n (n - 1)
      in
      send_n 4;
      if m.upload_chunks = [] then Net.send c (Protocol.Vid_done { owner = m.my_pid })
    end;
    Net.flush c;
    if c.Net.closed then begin
      m.conn <- Offline;
      (* a Reject already put us back on the title with its own toast;
         only an unexpected drop mid-lobby/game deserves this one *)
      if m.screen <> Game_state.Title then begin
        toast ~error:true "DISCONNECTED FROM SERVER";
        m.screen <- Game_state.Title
      end
    end
  | None -> ()

(* ---------------- prank upload ---------------- *)

let begin_upload path_or_url =
  (* http(s) links are fetched server-side first (browser-hosted players have
     no way to drop files on this machine), then treated like a picked file *)
  let resolved =
    if Prank.is_url path_or_url then Prank.fetch_url path_or_url else Ok path_or_url
  in
  let checked =
    Result.bind resolved (fun path -> Result.map (fun _size -> path) (Prank.validate path))
  in
  match checked with
  | Error reason -> toast ~error:true (Printf.sprintf "UPLOAD FAILED - %s" reason)
  | Ok path ->
    let bytes = Prank.read_file path in
    let fname = String.uppercase_ascii (Filename.basename path) in
    (match m.conn with
    | Offline ->
      Prank.store_video m.prank ~owner:0 ~fname bytes;
      synth_offline_players ();
      toast "VIDEO ARMED. DON'T TOUCH ANY WALLS."
    | Online c ->
      (* keep a local copy too — the server only fans out to the others *)
      Prank.store_video m.prank ~owner:m.my_pid ~fname bytes;
      Net.send c
        (Protocol.Vid_meta
           { owner = m.my_pid; fname; size = String.length bytes; md5 = Prank.md5_hex bytes });
      m.upload_chunks <- Prank.chunks_of_bytes bytes;
      m.upload_total <- List.length m.upload_chunks)

(* ---------------- per-screen input ---------------- *)

(* [upper]: names/codes are stored uppercase; file paths must keep their real
   case (the font uppercases at draw time anyway). *)
let text_input_key ?(upper = true) ?(extra = "") c ~(target : string) ~max_len =
  let add ch =
    if String.length target >= max_len then target else target ^ String.make 1 ch
  in
  match c with
  | '\b' | '\127' -> if target = "" then target else String.sub target 0 (String.length target - 1)
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '/' | ' ' ->
    add (if upper then Char.uppercase_ascii c else c)
  | _ when String.contains extra c -> add c
  | _ -> target

let handle_title_key c =
  match c with
  | '\t' -> m.focus_code <- not m.focus_code
  | '\r' | '\n' -> ()
  | _ ->
    if m.focus_code then m.code_input <- text_input_key c ~target:m.code_input ~max_len:10
    else m.name <- text_input_key c ~target:m.name ~max_len:8

(* HOST asks the server for a fresh room (and its code, shown in the lobby);
   JOIN sends the typed code and the server routes us to that room. *)
let handle_title_click pos =
  if Render.button_hit Render.title_host_btn pos then begin
    let code = if !room_arg = "" then None else Some !room_arg in
    if !offline_arg then start_offline ()
    else if connect_to_server ~code ~create:true then m.status <- "OPENING A ROOM..."
    else start_offline () (* graceful cut line: no server -> solo *)
  end
  else if Render.button_hit Render.title_join_btn pos then begin
    if !offline_arg then toast ~error:true "OFFLINE MODE - HOST A SOLO MAZE INSTEAD"
    else if String.trim m.code_input = "" then begin
      m.focus_code <- true;
      toast ~error:true "TYPE A FRIEND'S ROOM CODE FIRST - OR HOST A NEW MAZE"
    end
    else if connect_to_server ~code:(Some (String.trim m.code_input)) ~create:false then
      m.status <- "JOINING..."
  end
  else if Render.button_hit Render.title_code_field pos then m.focus_code <- true
  else if Render.button_hit Render.title_name_field pos then m.focus_code <- false

(* Offline, the lobby is local state: picks/ready mutate the synth roster and
   START launches the solo maze directly. Online, everything goes via server. *)
let handle_lobby_click pos =
  let solo = m.conn = Offline in
  (match List.find_index (fun i -> Render.button_hit (Render.lobby_card i) pos) [ 0; 1; 2; 3 ] with
  | Some i ->
    if solo then begin
      (* swapping character clears ready, per the handoff's lobby rules *)
      let swapped = match my_player () with Some p -> p.chr <> Some i | None -> true in
      m.players <-
        List.map
          (fun (p : Protocol.player_info) ->
            { p with chr = Some i; ready = (p.ready && not swapped) })
          m.players;
      toast (Printf.sprintf "%s IT IS. LOOKING SHARP." (Theme.character i).cname)
    end
    else send (Protocol.Pick_char { chr = i })
  | None -> ());
  if Render.button_hit Render.lobby_ready_btn pos then begin
    let ready = match my_player () with Some p -> not p.ready | None -> true in
    if solo then
      m.players <- List.map (fun (p : Protocol.player_info) -> { p with ready }) m.players
    else send (Protocol.Set_ready { ready })
  end
  else if Render.button_hit Render.lobby_prank_btn pos then m.screen <- Game_state.Prank_setup
  else if Render.button_hit Render.lobby_start_btn pos && is_host () then begin
    if solo then begin
      let all_ready = List.for_all (fun (p : Protocol.player_info) -> p.ready) m.players in
      if all_ready then start_offline_game () else toast "HIT READY FIRST - EVEN SOLO HAS RULES"
    end
    else send (Protocol.Request_start { harder = false; rematch = false })
  end

let handle_prank_click pos =
  if Render.button_hit Render.prank_back_btn pos then m.screen <- Game_state.Lobby
  else
    List.iteri
      (fun row (p : Protocol.player_info) ->
        if p.pid = m.my_pid && Render.button_hit (Render.prank_action_btn ~row) pos then
          (* typed path takes priority; otherwise open the system file picker *)
          if m.prank_input <> "" then begin
            begin_upload m.prank_input;
            m.prank_input <- ""
          end
          else
            match Prank.choose_file () with
            | Some path -> begin_upload path
            | None ->
              if Prank.has_picker () then toast "NO FILE PICKED - KEEPING THINGS AS THEY WERE"
              else toast "NO FILE DIALOG ON THIS MACHINE - TYPE A PATH OR LINK BELOW, THEN ENTER")
      m.players

let request_rematch ~harder =
  match m.conn with
  | Offline -> start_offline_game ()
  | Online _ -> send (Protocol.Request_start { harder; rematch = true })

let handle_endscreen_click pos ~win =
  let back, other, lobby =
    if win then (Render.win_back_btn, Some Render.win_harder_btn, Render.win_lobby_btn)
    else (Render.blame_back_btn, None, Render.blame_lobby_btn)
  in
  if Render.button_hit back pos && is_host () then request_rematch ~harder:false
  else if (match other with Some b -> Render.button_hit b pos | None -> false) && is_host () then
    request_rematch ~harder:true
  else if Render.button_hit lobby pos && is_host () then begin
    m.game <- None;
    send Protocol.Request_lobby; (* server echoes To_lobby so non-hosts follow *)
    m.screen <- Game_state.Lobby
  end

(* ---------------- playing tick (fixed 60Hz) ---------------- *)

let local_loss g pos =
  match m.conn with
  | Offline ->
    g.loss <- Some (g.my_section, (if Hashtbl.mem m.prank 0 then Some 0 else None), now () -. g.started_at);
    m.screen <- Game_state.Loss_slam (now ())
  | Online _ ->
    let x, y = pos in
    send (Protocol.Loss { x; y })

let step_playing g =
  if g.paused <> None then ()
  else begin
    let mx, my = Graphics.mouse_pos () in
    let mouse = (float_of_int mx, float_of_int my) in
    let t = now () in
    (* The cursor stays pinned to the spawn pad until the MOUSE comes to it
       ("hands ready" is literal). Once engaged, walls are live everywhere
       outside the spawn circle — no timed grace, so no phasing through
       walls to the goal. *)
    if not g.engaged then begin
      let sx, sy = g.maze.sections.(g.my_section).spawn in
      let dx = fst mouse -. sx and dy = snd mouse -. sy in
      if sqrt ((dx *. dx) +. (dy *. dy)) < Maze.spawn_safe_radius then g.engaged <- true
    end;
    if g.engaged then g.cursor <- Physics.step g.cursor ~mouse;
    (* trail: sample every 30ms, keep 5 *)
    if t -. g.last_trail >= Game_state.trail_sample then begin
      g.last_trail <- t;
      g.trail <- g.cursor.pos :: (if List.length g.trail >= 5 then List.filteri (fun i _ -> i < 4) g.trail else g.trail)
    end;
    let me_finished = g.finished.(g.my_section) in
    if (not me_finished) && g.engaged then begin
      let in_grace = Collision.in_spawn_safe g.maze ~player:g.my_section g.cursor.pos in
      (if not in_grace then
         match Collision.sweep g.maze ~player:g.my_section ~gate_open:g.gate_open ~prev:g.cursor.prev ~pos:g.cursor.pos with
         | Some (_, p) -> local_loss g p
         | None ->
           (* survived this tick: log the closest shave for the clutch stat *)
           g.clutch <- Float.min g.clutch (Collision.clearance g.maze g.cursor.pos));
      if (not g.key_got) && Collision.at_key g.maze ~player:g.my_section g.cursor.pos then begin
        g.key_got <- true;
        toast "KEY GET! NOW THE GOAL. GENTLY."
      end;
      if Collision.at_goal g.maze ~player:g.my_section g.cursor.pos then begin
        if not g.key_got then begin
          if t -. g.last_key_hint > 2.0 then begin
            g.last_key_hint <- t;
            toast "THE GOAL IS LOCKED - GRAB YOUR KEY FIRST"
          end
        end
        else
          match m.conn with
          | Offline ->
            handle_finished g ~section:g.my_section ~time:(t -. g.started_at);
            if Array.for_all (fun f -> f) g.finished then begin
              g.win_times <- Some [ (0, g.finish_times.(0)) ];
              g.confetti <- make_confetti g;
              m.screen <- Game_state.Win_screen
            end
          | Online _ -> send Protocol.Finish
      end
    end;
    (* net send at 30Hz *)
    if t -. g.last_cursor_send >= 1. /. 30. then begin
      g.last_cursor_send <- t;
      let x, y = g.cursor.pos in
      send (Protocol.Cursor { x; y })
    end;
    g.pings <- List.filter (fun (_, _, at) -> t -. at < 0.5) g.pings
  end

(* Lobby: dribble our raw mouse to the room at ~30Hz so friends see our cursor
   move. Inert offline (no peers) and skipped when the pointer hasn't moved. *)
let step_lobby () =
  match online () with
  | None -> ()
  | Some _ ->
    let t = now () in
    if t -. m.last_lobby_send >= 1. /. 30. then begin
      let mx, my = Graphics.mouse_pos () in
      if (mx, my) <> m.last_lobby_mouse then begin
        m.last_lobby_send <- t;
        m.last_lobby_mouse <- (mx, my);
        send (Protocol.Lobby_mouse { x = float_of_int mx; y = float_of_int my })
      end
    end

let handle_playing_click g pos =
  ignore pos;
  let t = now () in
  (* finished players roam as ghosts; click = cheer ping, rate-limit 1/s *)
  if g.finished.(g.my_section) && t -. g.last_ping >= 1.0 then begin
    g.last_ping <- t;
    let x, y = g.cursor.pos in
    g.pings <- (x, y, t) :: g.pings;
    send (Protocol.Ping_emote { x; y })
  end

(* ---------------- drawing ---------------- *)

let hud_statuses g =
  Array.to_list
    (Array.init g.n (fun s ->
         if g.finished.(s) then Printf.sprintf "DONE %s" (Game_state.fmt_time g.finish_times.(s))
         else "IN MAZE"))

let draw_game g ~overlay_countdown =
  Render.clear ();
  Render.draw_maze_base g.maze ~dim_sections:g.finished;
  (* only my own key state is known; others' keys show until they finish *)
  let keys = Array.init g.n (fun s -> if s = g.my_section then g.key_got else false) in
  Render.draw_pads g.maze ~finished:g.finished ~keys ~chars:g.chr_of_section ~now:(now ());
  Render.draw_gates g.maze ~gate_open:g.gate_open ~opened_at:g.opened_at ~chars:g.chr_of_section
    ~names:g.name_of_section ~now:(now ());
  (* remote cursors (cosmetic) *)
  List.iter
    (fun (section, x, y) ->
      if section <> g.my_section then
        Render.draw_cursor ~chr:g.chr_of_section.(section) ~ghost:g.finished.(section) ~speed:0.
          ~trail:[] (x, y))
    g.remote;
  (* own cursor *)
  Render.draw_cursor ~chr:g.chr_of_section.(g.my_section) ~ghost:g.finished.(g.my_section)
    ~speed:(Physics.speed g.cursor) ~trail:g.trail g.cursor.pos;
  List.iter (fun (x, y, at) -> Render.draw_ping (x, y) ~age:(now () -. at)) g.pings;
  let elapsed = if overlay_countdown = None then now () -. g.started_at else 0. in
  Render.draw_hud ~room_code:m.room_code
    ~players:(Array.to_list g.chr_of_section)
    ~statuses:(hud_statuses g) ~elapsed:(max 0. elapsed);
  (match g.banner with
  | Some (text, at) when now () -. at < Game_state.banner_duration ->
    Render.draw_toast ~error:false text
  | Some _ -> g.banner <- None
  | None -> ());
  (match overlay_countdown with
  | Some (label, beat_elapsed) -> Render.draw_countdown_overlay label ~beat_elapsed
  | None ->
    (* GO!! flash + "mouse here" hint right after the countdown *)
    if not g.finished.(g.my_section) then begin
      if elapsed < Game_state.go_flash_duration then Render.draw_go_flash ~elapsed
      else if not g.engaged then
        Render.draw_engage_hint g.maze.sections.(g.my_section).spawn
          ~name:g.name_of_section.(g.my_section) ~now:(now ())
    end);
  match g.paused with Some retry -> Render.draw_pause_overlay ~retry | None -> ()

let blame_rows g culprit_section t =
  List.init g.n (fun s ->
      let name = g.name_of_section.(s) in
      let line =
        if s = culprit_section then Printf.sprintf "TOUCHED A WALL AT %s" (Game_state.fmt_time t)
        else if g.finished.(s) then
          Printf.sprintf "FINISHED - %s" (Game_state.fmt_time g.finish_times.(s))
        else begin
          let pos =
            if s = g.my_section then g.cursor.pos
            else
              match List.find_opt (fun (rs, _, _) -> rs = s) g.remote with
              | Some (_, x, y) -> (x, y)
              | None -> g.maze.sections.(s).spawn
          in
          Printf.sprintf "SURVIVED %s - %d%% CLEARED" (Game_state.fmt_time t)
            (Maze.progress_pct g.maze ~player:s pos)
        end
      in
      { Render.br_chr = g.chr_of_section.(s); br_name = name; br_line = line;
        br_culprit = s = culprit_section })

let draw_current () =
  (match m.screen with
  | Game_state.Title ->
    Render.draw_title ~name:m.name ~code:m.code_input ~focus_code:m.focus_code ~status:m.status
      ~time:(now ())
  | Game_state.Lobby ->
    let any_no_video =
      List.exists (fun (p : Protocol.player_info) -> p.vstatus = Protocol.No_video) m.players
    in
    Render.draw_lobby ~room_code:m.room_code ~players:m.players ~me:(Some m.my_pid) ~host:m.host
      ~any_no_video ~solo:(m.conn = Offline) ~mouse:(Graphics.mouse_pos ())
      ~peer_cursors:m.lobby_cursors
  | Game_state.Prank_setup ->
    let uploading_pct =
      if m.upload_total > 0 && m.upload_chunks <> [] then
        Some ((m.upload_total - List.length m.upload_chunks) * 100 / m.upload_total)
      else None
    in
    Render.draw_prank_setup ~players:m.players ~me:(Some m.my_pid) ~path_input:m.prank_input
      ~uploading_pct ~my_size_mb:(Prank.size_mb m.prank m.my_pid)
  | Game_state.Countdown t0 ->
    (match m.game with
    | Some g ->
      let e = now () -. t0 in
      let label, beat_elapsed =
        match Game_state.countdown_phase e with
        | Some i ->
          (Game_state.countdown_labels.(i), e -. (float_of_int i *. Game_state.countdown_step))
        | None -> ("GO!!", 0.)
      in
      draw_game g ~overlay_countdown:(Some (label, beat_elapsed))
    | None -> ())
  | Game_state.Playing -> ( match m.game with Some g -> draw_game g ~overlay_countdown:None | None -> ())
  | Game_state.Win_screen ->
    (match m.game with
    | Some g ->
      let time =
        match g.win_times with
        | Some ts -> List.fold_left (fun a (_, t) -> max a t) 0. ts
        | None -> 0.
      in
      let fastest =
        match g.win_times with
        | Some ((p0, t0) :: rest) ->
          let pid, t = List.fold_left (fun (bp, bt) (p, t) -> if t < bt then (p, t) else (bp, bt)) (p0, t0) rest in
          let s = Option.value (section_of_pid g pid) ~default:0 in
          [ Printf.sprintf "FASTEST - %s %s" g.name_of_section.(s) (Game_state.fmt_time t) ]
        | _ -> []
      in
      (* clutch = smallest wall clearance survived; only my own run is
         measured locally, so name it only when that's unambiguous (solo) *)
      let clutch =
        if g.clutch = infinity then []
        else
          [ Printf.sprintf "CLUTCH - %s %dPX TO SPARE"
              (if g.n = 1 then g.name_of_section.(g.my_section) else "YOU")
              (max 0 (int_of_float (Float.round g.clutch))) ]
      in
      let gates = [ Printf.sprintf "GATES OPENED - %d" (Array.length g.maze.gates) ] in
      let confetti =
        List.map (fun (x, y, _, _, chr, kind) -> (x, y, chr, kind)) g.confetti
      in
      Render.draw_win ~n:g.n ~chars:g.chr_of_section ~time ~seed:g.seed
        ~flavor:(Printf.sprintf "%s - %s" (Maze.flavor_name g.maze.flavor) (Maze.mode_name g.maze.mode))
        ~quip:(Game_state.pick_win_quip g.seed) ~stats:(fastest @ clutch @ gates)
        ~is_host:(is_host ()) ~confetti ~now:(now ())
    | None -> ())
  | Game_state.Loss_slam t0 ->
    (match m.game with
    | Some g ->
      let culprit = match g.loss with Some (c, _, _) -> c | None -> 0 in
      let shake =
        if now () -. t0 < Game_state.shake_duration then
          let rng = Rng.create (Int64.of_float ((now () -. t0) *. 240.)) in
          (Rng.int rng 13 - 6, Rng.int rng 13 - 6)
        else (0, 0)
      in
      Render.draw_loss_slam ~culprit:g.chr_of_section.(culprit)
        ~name:g.name_of_section.(culprit) ~shake ~elapsed:(now () -. t0)
    | None -> ())
  | Game_state.Loss_video -> () (* Prank.play draws synchronously in update *)
  | Game_state.Blame_report ->
    (match m.game with
    | Some g ->
      (match g.loss with
      | Some (culprit, _, t) ->
        let quip = Game_state.pick_quip g.seed g.name_of_section.(culprit) in
        Render.draw_blame ~rows:(blame_rows g culprit t) ~quip ~is_host:(is_host ())
      | None -> ())
    | None -> ()));
  (match m.toast with
  | Some (text, error, at) when now () -. at < Game_state.toast_duration ->
    (* lift the toast above each screen's bottom controls *)
    let y =
      match m.screen with
      | Game_state.Lobby -> 108
      | Game_state.Prank_setup -> 192
      | Game_state.Win_screen -> 180
      | Game_state.Blame_report -> 130
      | _ -> 16
    in
    Render.draw_toast ~y ~error text
  | Some _ -> m.toast <- None
  | None -> ());
  Render.present ()

(* ---------------- state transitions driven by time ---------------- *)

let update_screen () =
  match m.screen with
  | Game_state.Countdown t0 ->
    (match Game_state.countdown_phase (now () -. t0) with
    | None ->
      (match m.game with
      | Some g ->
        g.started_at <- now ();
        toast
          (Printf.sprintf "MAZE #%04d: %s - %s" (Maze.short_id g.seed)
             (Maze.flavor_name g.maze.flavor) (Maze.mode_name g.maze.mode))
      | None -> ());
      m.screen <- Game_state.Playing
    | Some _ -> ())
  | Game_state.Loss_slam t0 when now () -. t0 >= Game_state.slam_duration ->
    (* beat 2: prank video, fullscreen, blocking (round is over) *)
    (match m.game with
    | Some g ->
      let video_owner, culprit = match g.loss with Some (c, v, _) -> (v, c) | None -> (None, 0) in
      let caption =
        match video_owner with
        | Some pid ->
          let uploader =
            match List.find_opt (fun (p : Protocol.player_info) -> p.pid = pid) m.players with
            | Some p -> p.pname
            | None -> "SOMEONE"
          in
          let fname =
            match Hashtbl.find_opt m.prank pid with
            | Some s -> s.Prank.fname
            | None -> "AIRHORN_BABY.MP4"
          in
          Printf.sprintf "%s - UPLOADED BY %s" fname uploader
        | None -> "AIRHORN_BABY.MP4 - HOUSE DEFAULT"
      in
      ignore culprit;
      Prank.play m.prank ~video_owner ~caption;
      m.screen <- Game_state.Blame_report
    | None -> m.screen <- Game_state.Blame_report)
  | _ -> ()

(* ---------------- input pump ---------------- *)

let handle_click pos =
  match m.screen with
  | Game_state.Title -> handle_title_click pos
  | Game_state.Lobby -> handle_lobby_click pos
  | Game_state.Prank_setup -> handle_prank_click pos
  | Game_state.Playing -> ( match m.game with Some g -> handle_playing_click g pos | None -> ())
  | Game_state.Win_screen -> handle_endscreen_click pos ~win:true
  | Game_state.Blame_report -> handle_endscreen_click pos ~win:false
  | _ -> ()

let handle_key c =
  match m.screen with
  | Game_state.Title -> handle_title_key c
  | Game_state.Prank_setup ->
    if c = '\r' || c = '\n' then begin
      if m.prank_input <> "" then begin
        begin_upload m.prank_input;
        m.prank_input <- ""
      end
    end
    else
      (* extra chars cover http(s) links: scheme, query strings, escapes *)
      m.prank_input <-
        text_input_key ~upper:false ~extra:":?=&%~+#@!,;()" c ~target:m.prank_input ~max_len:300
  | Game_state.Playing when c = '\027' ->
    toast "YOU CAN'T PAUSE CO-OP - DON'T DIE"
  | _ -> ()

let pump_input () =
  while Graphics.key_pressed () do
    handle_key (Graphics.read_key ())
  done;
  let down = Graphics.button_down () in
  if down && not m.last_button then begin
    let x, y = Graphics.mouse_pos () in
    handle_click (x, y)
  end;
  m.last_button <- down

(* ---------------- smoke test: draw every screen once, exit ---------------- *)

let smoke () =
  m.players <-
    [ { Protocol.pid = 0; pname = "AVA"; chr = Some 0; ready = true; vstatus = Protocol.Has_video "CAT.MP4" };
      { Protocol.pid = 1; pname = "BEN"; chr = Some 1; ready = false; vstatus = Protocol.Uploading 40 };
      { Protocol.pid = 2; pname = "CLEO"; chr = Some 2; ready = true; vstatus = Protocol.Default_video } ];
  m.my_pid <- 0;
  m.host <- 0;
  synth_offline_players ();
  m.players <-
    [ { Protocol.pid = 0; pname = "AVA"; chr = Some 0; ready = true; vstatus = Protocol.No_video };
      { Protocol.pid = 1; pname = "BEN"; chr = Some 1; ready = false; vstatus = Protocol.Uploading 40 } ];
  m.lobby_cursors <- [ (1, 760., 420.) ]; (* BEN's live lobby cursor, for the render path *)
  new_game ~seed:42L ~n:2 ~assignments:[ (0, 0); (1, 1) ];
  let g = Option.get m.game in
  g.started_at <- now ();
  handle_finished g ~section:1 ~time:41.;
  let screens =
    [ Game_state.Title; Game_state.Lobby; Game_state.Prank_setup; Game_state.Countdown (now ());
      Game_state.Playing; Game_state.Win_screen; Game_state.Loss_slam (now ());
      Game_state.Blame_report ]
  in
  List.iteri
    (fun i s ->
      m.screen <- s;
      (match s with
      | Game_state.Win_screen -> g.win_times <- Some [ (0, 30.); (1, 41.) ]
      | Game_state.Loss_slam _ | Game_state.Blame_report -> g.loss <- Some (0, None, 12.3)
      | _ -> ());
      draw_current ();
      (* SMOKE_SHOTS=<dir> saves a screenshot per screen (needs imagemagick) *)
      (match Sys.getenv_opt "SMOKE_SHOTS" with
      | Some dir ->
        ignore (Sys.command (Printf.sprintf "import -window root %s/screen%02d.png 2>/dev/null" dir i))
      | None -> ());
      Unix.sleepf 0.15)
    screens;
  print_endline "smoke ok"

(* ---------------- main ---------------- *)

let () =
  (Sys.set_signal Sys.sigpipe Sys.Signal_ignore [@alert "-unsafe_multidomain"]);
  let args =
    [ ("--offline", Arg.Set offline_arg, "solo offline mode (slice 1 — always works)");
      ("--host", Arg.Set_string host_arg, "server host (default 127.0.0.1)");
      ("--port", Arg.Set_int port_arg, "server port (default 7777)");
      ("--name", Arg.String (fun s -> m.name <- String.uppercase_ascii s), "nickname");
      ("--at", Arg.Set_string at_arg, "window position as x,y (for WM-less displays)");
      ("--room", Arg.String (fun s -> room_arg := String.uppercase_ascii (String.trim s)),
       "fixed room code: pre-fills JOIN, HOST opens this exact room");
      ("--smoke", Arg.Set smoke_arg, "draw all screens once and exit") ]
  in
  Arg.parse args (fun _ -> ()) "steady client";
  m.code_input <- !room_arg;
  let position =
    match String.split_on_char ',' !at_arg with
    | [ x; y ] -> ( try Printf.sprintf "+%d+%d" (int_of_string x) (int_of_string y) with _ -> "")
    | _ -> ""
  in
  Graphics.open_graph (Printf.sprintf " %dx%d%s" Theme.screen_w Theme.screen_h position);
  Graphics.set_window_title "STEADY!";
  Graphics.auto_synchronize false;
  if !smoke_arg then smoke ()
  else begin
    let last = ref (now ()) in
    let acc = ref 0. in
    while true do
      let t = now () in
      acc := !acc +. (t -. !last);
      last := t;
      pump_input ();
      drain_network ();
      if m.screen = Game_state.Lobby then step_lobby ();
      (* fixed 60Hz physics steps, accumulator style *)
      while !acc >= tick do
        acc := !acc -. tick;
        match (m.screen, m.game) with
        | Game_state.Playing, Some g -> step_playing g
        | Game_state.Win_screen, Some g -> step_confetti g
        | _ -> ()
      done;
      update_screen ();
      draw_current ();
      Unix.sleepf 0.004
    done
  end
