open! Core
module G = Canvas_graphics
module Geometry = Knot_maze.Geometry
module Level_spec = Knot_maze.Level_spec
module Protocol = Knot_protocol.Protocol

let max_clip_bytes = 15. *. 1024. *. 1024.
let interpolation_delay_ms = 80.
let stripes_storage_key = "knot-alone:stripes"
let sound_storage_key = "knot-alone:sound"

module Pal_buffer = struct
  (* Two most recent server positions, for interpolation. *)
  type t =
    { mutable prev_at : float
    ; mutable prev : Protocol.Pal_position.t
    ; mutable next_at : float
    ; mutable next : Protocol.Pal_position.t
    }

  let create ~at position = { prev_at = at; prev = position; next_at = at; next = position }

  let push t ~at position =
    t.prev_at <- t.next_at;
    t.prev <- t.next;
    t.next_at <- at;
    t.next <- position

  let sample t ~at : Protocol.Pal_position.t =
    let span = t.next_at -. t.prev_at in
    let fraction =
      match Float.( > ) span 1. with
      | false -> 1.
      | true -> Float.clamp_exn ((at -. t.prev_at) /. span) ~min:0. ~max:1.
    in
    { t.next with
      x = t.prev.x +. ((t.next.x -. t.prev.x) *. fraction)
    ; y = t.prev.y +. ((t.next.y -. t.prev.y) *. fraction)
    }
end

module State = struct
  type screen =
    | Landing
    | Lobby
    | Game
    | Won
    | Gotcha

  type t =
    { audio : Audio.t
    ; mutable prank : Prank.t option
    ; mutable scene : Scene.t option
    ; mutable ws : Browser.Ws.t option
    ; mutable screen : screen
    ; mutable my_slot : int
    ; mutable room_code : string
    ; mutable room : Protocol.Room_info.t option
    ; mutable geometry : Geometry.t option
    ; mutable armed : bool array
    ; mutable exit_unlocked : bool
    ; mutable my_live : bool
    ; mutable mouse : float * float
    ; mutable level_started_at : float
    ; mutable overlay_hold : bool
    ; mutable gotcha_after_overlay : bool
    ; mutable window_left_sent : bool
    ; pals : Pal_buffer.t Hashtbl.M(Int).t
    ; preloaded_clip_versions : int Hashtbl.M(Int).t
    ; mutable show_stripes : bool
    }

  let create () =
    { audio = Audio.create ()
    ; prank = None
    ; scene = None
    ; ws = None
    ; screen = Landing
    ; my_slot = -1
    ; room_code = ""
    ; room = None
    ; geometry = None
    ; armed = [| false; false; false |]
    ; exit_unlocked = false
    ; my_live = false
    ; mouse = 450., 570.
    ; level_started_at = 0.
    ; overlay_hold = false
    ; gotcha_after_overlay = false
    ; window_left_sent = false
    ; pals = Hashtbl.create (module Int)
    ; preloaded_clip_versions = Hashtbl.create (module Int)
    ; show_stripes = true
    }
end

open State

let escape_html text =
  String.concat_map text ~f:(function
    | '&' -> "&amp;"
    | '<' -> "&lt;"
    | '>' -> "&gt;"
    | '"' -> "&quot;"
    | '\'' -> "&#39;"
    | c -> String.of_char c)

let set_screen t screen =
  t.screen <- screen;
  Browser.set_screen
    (match screen with
     | Landing -> "landing"
     | Lobby -> "lobby"
     | Game -> "game"
     | Won -> "won"
     | Gotcha -> "gotcha")

let toast_counter = ref 0
let toast_visible_ms = 3200.

let toast ?(kind = "info") text =
  incr toast_counter;
  let id = [%string "toast-%{!toast_counter#Int}"] in
  Browser.append_html
    (Browser.by_id_exn "toasts")
    [%string {|<div id="%{id}" class="toast %{kind}">%{escape_html text}</div>|}];
  Browser.timeout ~ms:toast_visible_ms (fun () ->
    Option.iter (Browser.by_id_opt id) ~f:Browser.remove_element)

let send t message =
  match t.ws with
  | None -> ()
  | Some ws -> Browser.Ws.send ws (Protocol.Client_to_server.to_wire message)

let name_of_slot t slot =
  let fallback = Protocol.Pals.canonical_name ~slot in
  match t.room with
  | None -> fallback
  | Some room ->
    List.find_map room.players ~f:(fun player ->
      match player.slot = slot with
      | true -> Some player.name
      | false -> None)
    |> Option.value ~default:fallback

let is_host t =
  match t.room with
  | None -> false
  | Some room -> [%equal: int option] room.host (Some t.my_slot)

let player_info t slot =
  Option.bind t.room ~f:(fun room ->
    List.find room.players ~f:(fun player -> player.slot = slot))

(* --- Lobby rendering ------------------------------------------------- *)

let role_badge (room : Protocol.Room_info.t) slot =
  match [%equal: int option] room.runner (Some slot) with
  | true -> {|<span class="badge runner">runner</span>|}
  | false ->
    let plate_names = [| "left plate"; "right plate"; "bottom plate" |] in
    List.find_mapi room.plate_owners ~f:(fun index owner ->
      match [%equal: int option] owner (Some slot) with
      | true -> Some [%string {|<span class="badge">%{plate_names.(index)}</span>|}]
      | false -> None)
    |> Option.value ~default:""

let render_lobby t =
  match t.room with
  | None -> ()
  | Some room ->
    Browser.set_text (Browser.by_id_exn "room-code") t.room_code;
    Browser.set_input_value
      (Browser.by_id_exn "join-link")
      (Browser.page_origin_path () ^ "?room=" ^ t.room_code);
    let cards =
      List.init Protocol.Pals.count ~f:(fun slot ->
        match List.find room.players ~f:(fun player -> player.slot = slot) with
        | None ->
          [%string
            {|<div class="pal-card empty pal-%{slot#Int}"><span class="dot"></span><span class="pal-name muted">waiting for a pal…</span></div>|}]
        | Some player ->
          let you = slot = t.my_slot in
          let host_badge =
            match [%equal: int option] room.host (Some slot) with
            | true -> {|<span class="badge host">host</span>|}
            | false -> ""
          in
          let clip_status =
            match player.has_clip with
            | true -> {|<span class="clip yes">🎬 clip loaded</span>|}
            | false -> {|<span class="clip">no clip yet</span>|}
          in
          let upload_button =
            match you with
            | true -> {|<button id="clip-upload-btn" class="mini">+ prank clip</button>|}
            | false -> ""
          in
          let you_marker =
            match you with
            | true -> {|<span class="you">(you)</span>|}
            | false -> ""
          in
          [%string
            {|<div class="pal-card pal-%{slot#Int}"><span class="dot"></span><span class="pal-name">%{escape_html player.name} %{you_marker}</span>%{host_badge}%{role_badge room slot}%{clip_status}%{upload_button}</div>|}])
      |> String.concat ~sep:"\n"
    in
    Browser.set_html (Browser.by_id_exn "pal-cards") cards;
    (* Re-bind the upload button (innerHTML replaced it). *)
    Option.iter (Browser.by_id_opt "clip-upload-btn") ~f:(fun button ->
      Browser.on_click button (fun () ->
        Browser.call0 (Browser.by_id_exn "clip-input") "click"));
    let host = is_host t in
    let classic = Browser.by_id_exn "classic-toggle" in
    Browser.set_checked classic room.classic_enabled;
    Browser.set_disabled classic (not host);
    let level_select = Browser.by_id_exn "level-select" in
    Browser.set_input_value level_select (Int.to_string room.start_level);
    Browser.set_disabled level_select (not host);
    let pals_select = Browser.by_id_exn "pals-select" in
    Browser.set_input_value pals_select (Int.to_string room.expected_pals);
    Browser.set_disabled pals_select (not host);
    let start_button = Browser.by_id_exn "start-btn" in
    Browser.set_disabled start_button (not host);
    let seated = List.length room.players in
    Browser.set_text
      (Browser.by_id_exn "lobby-hint")
      (match host with
       | true ->
         [%string
           "%{seated#Int}/%{room.expected_pals#Int} pals here — %{name_of_slot t (Option.value room.runner ~default:0)} runs for the exit"]
       | false -> [%string "%{seated#Int}/%{room.expected_pals#Int} pals here — the host starts the maze"]);
    (* Preload freshly uploaded clips so the fail cut is instant. *)
    List.iter room.players ~f:(fun player ->
      match player.has_clip with
      | false -> ()
      | true ->
        let known =
          Option.value (Hashtbl.find t.preloaded_clip_versions player.slot) ~default:(-1)
        in
        (match known = player.clip_version with
         | true -> ()
         | false ->
           Hashtbl.set t.preloaded_clip_versions ~key:player.slot ~data:player.clip_version;
           let video = Browser.by_id_exn [%string "preload-video-%{player.slot#Int}"] in
           Browser.set_prop_string video "preload" "auto";
           Browser.set_prop_bool video "muted" true;
           Browser.set_prop_string
             video
             "src"
             [%string "/clip/%{t.room_code}/%{player.slot#Int}?v=%{player.clip_version#Int}"]))

(* --- Game frame ------------------------------------------------------ *)

let canvas_scale () =
  let width, height = Browser.window_inner_size () in
  Float.clamp_exn
    (Float.min
       ((width -. 24.) /. Geometry.canvas_width)
       ((height -. 24.) /. Geometry.canvas_height))
    ~min:0.35
    ~max:2.5

let draw_frame t =
  match t.screen, t.geometry, t.scene with
  | Game, Some geometry, Some scene ->
    let now = Browser.now_ms () in
    let sample_at = now -. interpolation_delay_ms in
    let pals =
      Hashtbl.to_alist t.pals
      |> List.filter_map ~f:(fun (slot, buffer) ->
        match slot = t.my_slot with
        | true -> None
        | false -> Some (Pal_buffer.sample buffer ~at:sample_at))
    in
    Scene.draw
      scene
      { geometry
      ; room = t.room
      ; my_slot = t.my_slot
      ; armed = t.armed
      ; exit_unlocked = t.exit_unlocked
      ; pals
      ; mouse = t.mouse
      ; my_live = t.my_live
      ; elapsed_seconds = (now -. t.level_started_at) /. 1000.
      ; show_stripes = t.show_stripes
      ; scale = canvas_scale ()
      ; dpr = Browser.device_pixel_ratio ()
      }
  | (Landing | Lobby | Game | Won | Gotcha), _, _ -> ()

(* --- Server messages -------------------------------------------------- *)

let clip_url_for t slot =
  match player_info t slot with
  | Some player when player.has_clip ->
    Some [%string "/clip/%{t.room_code}/%{slot#Int}?v=%{player.clip_version#Int}"]
  | Some _ | None -> None

let fail_caption t ~by ~(cause : Protocol.Cause.t) =
  let name =
    match by = t.my_slot with
    | true -> "you"
    | false -> name_of_slot t by
  in
  match cause with
  | Wall_kiss -> [%string "%{name} kissed a wall — everyone pays"]
  | Teleport_jump -> [%string "%{name} tried to teleport — everyone pays"]
  | Window_left -> [%string "%{name} fled the window — everyone pays"]
  | Bumped { other_slot } ->
    let other = name_of_slot t other_slot in
    [%string "%{name} bumped into %{other} — everyone pays"]
  | Classic_pinch -> [%string "%{name} found the final pinch. it was always going to end this way"]

let begin_level t ~level =
  t.geometry <- Some (Geometry.build_exn (Level_spec.find_exn level));
  (match t.room with
   | None -> t.armed <- [| false; false; false |]
   | Some room ->
     t.armed <- Array.of_list_map room.plate_owners ~f:Option.is_none);
  t.exit_unlocked <- Array.for_all t.armed ~f:Fn.id;
  t.my_live <- false;
  t.overlay_hold <- false;
  t.window_left_sent <- false;
  t.level_started_at <- Browser.now_ms ();
  Hashtbl.clear t.pals;
  set_screen t Game;
  let spec = Level_spec.find_exn level in
  toast [%string "%{spec.index#Int} · %{spec.name}"]

let handle_message t (message : Protocol.Server_to_client.t) =
  match message with
  | Joined { code; you } ->
    t.room_code <- code;
    t.my_slot <- you;
    Browser.replace_url_query [%string "?room=%{code}"];
    set_screen t Lobby
  | Room_state room ->
    t.room <- Some room;
    (* Room_state is only broadcast while the room is in its lobby. *)
    (match t.screen with
     | Game | Won | Gotcha ->
       (match t.overlay_hold with
        | true -> t.gotcha_after_overlay <- false
        | false -> ());
       set_screen t Lobby
     | Landing | Lobby -> ());
    render_lobby t;
    (match room.note with
     | Some note -> toast note
     | None -> ())
  | Level_started { level } -> begin_level t ~level
  | Tick { pals; armed } ->
    let at = Browser.now_ms () in
    List.iter pals ~f:(fun pal ->
      (match pal.slot = t.my_slot with
       | true -> t.my_live <- pal.is_live
       | false -> ());
      match Hashtbl.find t.pals pal.slot with
      | Some buffer -> Pal_buffer.push buffer ~at pal
      | None -> Hashtbl.set t.pals ~key:pal.slot ~data:(Pal_buffer.create ~at pal));
    List.iteri armed ~f:(fun index is_armed ->
      match index < Array.length t.armed with
      | true -> t.armed.(index) <- is_armed
      | false -> ())
  | Plate_armed { index = _; by } ->
    Audio.chime_plate t.audio;
    toast [%string "%{name_of_slot t by} armed their plate ✓"]
  | Exit_unlocked ->
    t.exit_unlocked <- true;
    Audio.chime_unlock t.audio;
    (match t.room with
     | Some { runner = Some runner; _ } ->
       toast [%string "the exit is open — run, %{name_of_slot t runner}!"]
     | Some { runner = None; _ } | None -> toast "the exit is open!")
  | Failed { by; cause } ->
    t.overlay_hold <- true;
    t.gotcha_after_overlay <- Protocol.Cause.equal cause Classic_pinch;
    (match t.prank with
     | None -> ()
     | Some prank ->
       Prank.show
         prank
         ~clip_url:(clip_url_for t by)
         ~caption:(fail_caption t ~by ~cause)
         ~on_done:(fun () ->
           t.overlay_hold <- false;
           match t.gotcha_after_overlay with
           | false -> ()
           | true ->
             t.gotcha_after_overlay <- false;
             Browser.set_text
               (Browser.by_id_exn "gotcha-by")
               (fail_caption t ~by ~cause);
             Browser.set_disabled (Browser.by_id_exn "gotcha-lobby-btn") (not (is_host t));
             set_screen t Gotcha))
  | Level_cleared { level = _ } ->
    Audio.chime_clear t.audio;
    toast "knot untied — level clear!"
  | Game_won { fail_count } ->
    Audio.chime_won t.audio;
    Browser.set_text
      (Browser.by_id_exn "won-stats")
      (match fail_count with
       | 0 -> "a perfect run. not one wall kissed."
       | 1 -> "you made it — one prank suffered along the way."
       | n -> [%string "you made it — %{n#Int} pranks suffered along the way."]);
    Browser.set_disabled (Browser.by_id_exn "won-lobby-btn") (not (is_host t));
    set_screen t Won
  | Error_message { message } ->
    toast ~kind:"error" message;
    render_lobby t

(* --- Wiring ------------------------------------------------------------ *)

let ensure_ws t ~then_ =
  match t.ws with
  | Some ws when Browser.Ws.is_open ws -> then_ ()
  | Some _ | None ->
    let ws =
      Browser.Ws.connect
        ~path:"/ws"
        ~on_open:(fun () -> then_ ())
        ~on_message:(fun text ->
          match Protocol.Server_to_client.of_wire text with
          | Ok message -> handle_message t message
          | Error (_ : Error.t) -> ())
        ~on_close:(fun () ->
          t.ws <- None;
          (match t.screen with
           | Landing -> ()
           | Lobby | Game | Won | Gotcha ->
             toast ~kind:"error" "connection lost";
             set_screen t Landing))
    in
    t.ws <- Some ws

let mouse_to_design t event =
  let canvas : Browser.El.t = (Browser.canvas_exn "game-canvas" :> Browser.El.t) in
  let left, top, width, _height = Browser.bounding_rect canvas in
  match Float.( > ) width 0. with
  | false -> ()
  | true ->
    let client_x, client_y = Browser.event_client_xy event in
    let scale = width /. Geometry.canvas_width in
    t.mouse <- (client_x -. left) /. scale, (client_y -. top) /. scale

let bind_landing t =
  let name () = Browser.input_value (Browser.by_id_exn "name-input") in
  let create () =
    ensure_ws t ~then_:(fun () -> send t (Create_room { name = name () }))
  in
  let join () =
    let code = String.uppercase (String.strip (Browser.input_value (Browser.by_id_exn "code-input"))) in
    match String.is_empty code with
    | true -> toast ~kind:"error" "enter a room code first"
    | false -> ensure_ws t ~then_:(fun () -> send t (Join_room { code; name = name () }))
  in
  Browser.on_click (Browser.by_id_exn "create-btn") create;
  Browser.on_click (Browser.by_id_exn "join-btn") join;
  match Browser.location_search_param "room" with
  | None -> ()
  | Some code ->
    Browser.set_input_value (Browser.by_id_exn "code-input") (String.uppercase code)

let bind_lobby t =
  Browser.on_click (Browser.by_id_exn "copy-link") (fun () ->
    Browser.select_input_text (Browser.by_id_exn "join-link");
    Browser.exec_copy ();
    toast "link copied — send it to your pals");
  Browser.on_change (Browser.by_id_exn "classic-toggle") (fun () ->
    send t (Set_classic { enabled = Browser.is_checked (Browser.by_id_exn "classic-toggle") }));
  Browser.on_change (Browser.by_id_exn "level-select") (fun () ->
    match Int.of_string_opt (Browser.input_value (Browser.by_id_exn "level-select")) with
    | Some level -> send t (Set_start_level { level })
    | None -> ());
  Browser.on_change (Browser.by_id_exn "pals-select") (fun () ->
    match Int.of_string_opt (Browser.input_value (Browser.by_id_exn "pals-select")) with
    | Some count -> send t (Set_expected_pals { count })
    | None -> ());
  Browser.on_click (Browser.by_id_exn "start-btn") (fun () -> send t Start_game);
  Browser.on_change (Browser.by_id_exn "clip-input") (fun () ->
    let input = Browser.by_id_exn "clip-input" in
    match Browser.file_of_input input with
    | None -> ()
    | Some file ->
      let mime = Browser.file_mime file in
      (match String.is_prefix mime ~prefix:"video/" with
       | false -> toast ~kind:"error" "clips must be a video file"
       | true ->
         (match Float.( > ) (Browser.file_size file) max_clip_bytes with
          | true -> toast ~kind:"error" "15 MB max — trim the clip a little"
          | false ->
            toast "uploading clip…";
            Browser.upload_file
              ~url:[%string "/clip/%{t.room_code}/%{t.my_slot#Int}"]
              ~file
              ~on_result:(fun ok ->
                match ok with
                | true -> toast "clip locked in 🎬"
                | false -> toast ~kind:"error" "upload failed"))))

let bind_game t =
  Browser.listen_window "mousemove" (fun event -> mouse_to_design t event);
  let window_left () =
    match t.screen, t.overlay_hold, t.window_left_sent with
    | Game, false, false ->
      t.window_left_sent <- true;
      send t Window_left
    | (Landing | Lobby | Game | Won | Gotcha), _, _ -> ()
  in
  Browser.listen_window "blur" (fun _event -> window_left ());
  Browser.listen_document "mouseleave" (fun _event -> window_left ());
  Browser.listen_document "visibilitychange" (fun _event -> window_left ());
  (* Tweaks. *)
  let popover = Browser.by_id_exn "tweaks-pop" in
  Browser.on_click (Browser.by_id_exn "tweaks-btn") (fun () ->
    Browser.toggle_class popover "open");
  let stripes = Browser.by_id_exn "stripes-toggle" in
  Browser.set_checked stripes t.show_stripes;
  Browser.on_change stripes (fun () ->
    t.show_stripes <- Browser.is_checked stripes;
    Browser.storage_set stripes_storage_key (Bool.to_string t.show_stripes));
  let sound = Browser.by_id_exn "sound-toggle" in
  Browser.set_checked sound (Audio.is_enabled t.audio);
  Browser.on_change sound (fun () ->
    Audio.set_enabled t.audio (Browser.is_checked sound);
    Browser.storage_set sound_storage_key (Bool.to_string (Audio.is_enabled t.audio)))

let bind_end_screens t =
  Browser.on_click (Browser.by_id_exn "won-lobby-btn") (fun () -> send t Return_to_lobby);
  Browser.on_click (Browser.by_id_exn "gotcha-lobby-btn") (fun () ->
    send t Return_to_lobby)

let run () =
  let t = State.create () in
  (match Browser.storage_get stripes_storage_key with
   | Some "false" -> t.show_stripes <- false
   | Some _ | None -> ());
  (match Browser.storage_get sound_storage_key with
   | Some "false" -> Audio.set_enabled t.audio false
   | Some _ | None -> ());
  t.scene <- Some (Scene.create (G.attach (Browser.canvas_exn "game-canvas")));
  t.prank <- Some (Prank.create ~audio:t.audio);
  bind_landing t;
  bind_lobby t;
  bind_game t;
  bind_end_screens t;
  (* First gesture unlocks audio and blesses the prank video for unmuted
     autoplay later. *)
  let blessed = ref false in
  Browser.listen_document "pointerdown" (fun _event ->
    match !blessed with
    | true -> ()
    | false ->
      blessed := true;
      Audio.unlock t.audio;
      Option.iter t.prank ~f:Prank.bless);
  (* 30 Hz cursor stream; the server ignores everything outside Playing. *)
  Browser.interval ~ms:(1000. /. Protocol.Timing.tick_hz) (fun () ->
    match t.screen, t.overlay_hold with
    | Game, false ->
      let x, y = t.mouse in
      send t (Position { x; y });
      t.window_left_sent <- false
    | (Landing | Lobby | Game | Won | Gotcha), _ -> ());
  Browser.raf_loop (fun _timestamp -> draw_frame t);
  set_screen t Landing
