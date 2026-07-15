(* End-to-end drill against a *running* server: four websocket bots create a
   room, upload a clip over HTTP, arm all three plates, run the exit, then
   deliberately kiss a wall and watch the level restart. Exits 0 only if the
   whole story plays out; any missing beat times out and exits 1.

   Usage: [dune exec tools/e2e_bot.exe -- -port 8091] with the server
   already listening on that port. *)

open! Core
open! Async
module Geometry = Knot_maze.Geometry
module Level_spec = Knot_maze.Level_spec
module Protocol = Knot_protocol.Protocol

let step_px = 24.
let beat_timeout = Time_ns.Span.of_sec 30.

module Bot = struct
  type t =
    { name : string
    ; mutable slot : int
    ; mutable position : float * float
    ; from_server : string Pipe.Reader.t
    ; to_server : string Pipe.Writer.t
    }

  let connect ~port ~name =
    let uri = Uri.of_string [%string "ws://127.0.0.1:%{port#Int}/ws"] in
    let%bind connection = Cohttp_async_websocket.Client.create uri in
    let (_ : Cohttp.Response.t), websocket = Or_error.ok_exn connection in
    let from_server, to_server = Websocket.pipes websocket in
    return { name; slot = -1; position = 0., 0.; from_server; to_server }

  let send t (message : Protocol.Client_to_server.t) =
    Pipe.write_without_pushback t.to_server (Protocol.Client_to_server.to_wire message)

  (* Read (and drop) messages until [f] picks one. Ticks are chatter; the
     orchestration below always knows which beat it awaits next. *)
  let wait_for t ~what ~f =
    let rec loop () =
      match%bind Pipe.read t.from_server with
      | `Eof -> raise_s [%message "connection closed while waiting" (what : string) t.name]
      | `Ok text ->
        (match Protocol.Server_to_client.of_wire text with
         | Error (_ : Error.t) -> loop ()
         | Ok message ->
           (match f message with
            | Some value -> return value
            | None -> loop ()))
    in
    match%bind Clock_ns.with_timeout beat_timeout (loop ()) with
    | `Result value ->
      printf "  ✓ %s: %s\n%!" t.name what;
      return value
    | `Timeout -> raise_s [%message "timed out waiting" (what : string) t.name]

  let walk_to t ~x ~y =
    let rec advance () =
      let fx, fy = t.position in
      let remaining = Float.hypot (x -. fx) (y -. fy) in
      let next_x, next_y =
        match Float.( <= ) remaining step_px with
        | true -> x, y
        | false ->
          ( fx +. ((x -. fx) *. step_px /. remaining)
          , fy +. ((y -. fy) *. step_px /. remaining) )
      in
      t.position <- next_x, next_y;
      send t (Position { x = next_x; y = next_y });
      match Float.equal next_x x && Float.equal next_y y with
      | true -> return ()
      | false ->
        (* Let the writer flush between steps. *)
        let%bind () = Scheduler.yield () in
        advance ()
    in
    advance ()

  let walk_route t geometry ~route_index =
    let route = (Geometry.routes geometry).(route_index) in
    Deferred.List.iter ~how:`Sequential route.cells ~f:(fun cell ->
      let x, y = Geometry.cell_center geometry cell in
      walk_to t ~x ~y)

  let step_aside t =
    let x, y = t.position in
    walk_to t ~x:(x +. 12.) ~y:(y +. 12.)

  let enter_start t geometry =
    let x, y = Geometry.Rect.center (Geometry.start_box geometry) in
    t.position <- x, y;
    send t (Position { x; y })
end

let expect_joined (message : Protocol.Server_to_client.t) =
  match message with
  | Joined { code; you } -> Some (code, you)
  | Room_state _ | Level_started _ | Tick _ | Plate_armed _ | Exit_unlocked
  | Failed _ | Level_cleared _ | Game_won _ | Error_message _ -> None

let expect_level (message : Protocol.Server_to_client.t) ~level =
  match message with
  | Level_started { level = actual } when actual = level -> Some ()
  | Joined _ | Room_state _ | Level_started _ | Tick _ | Plate_armed _ | Exit_unlocked
  | Failed _ | Level_cleared _ | Game_won _ | Error_message _ -> None

let expect_plate (message : Protocol.Server_to_client.t) ~index =
  match message with
  | Plate_armed { index = actual; by = _ } when actual = index -> Some ()
  | Joined _ | Room_state _ | Level_started _ | Tick _ | Plate_armed _ | Exit_unlocked
  | Failed _ | Level_cleared _ | Game_won _ | Error_message _ -> None

let run ~port =
  let geometry = Geometry.build_exn (Level_spec.find_exn 1) in
  printf "connecting four pals…\n%!";
  let%bind you = Bot.connect ~port ~name:"you" in
  Bot.send you (Create_room { name = "BotYou" });
  let%bind code, you_slot =
    Bot.wait_for you ~what:"room created" ~f:expect_joined
  in
  you.slot <- you_slot;
  printf "  room code: %s\n%!" code;
  let join name =
    let%bind bot = Bot.connect ~port ~name in
    Bot.send bot (Join_room { code; name });
    let%bind (_ : string), slot = Bot.wait_for bot ~what:"joined" ~f:expect_joined in
    bot.slot <- slot;
    printf "  %s took slot %d\n%!" bot.name bot.slot;
    return bot
  in
  let%bind pip = join "BotPip" in
  let%bind kai = join "BotKai" in
  let%bind mo = join "BotMo" in
  (* Clip upload + readback over plain HTTP. *)
  let clip_bytes = "not really an mp4 but the server only checks the mime" in
  let uri = Uri.of_string [%string "http://127.0.0.1:%{port#Int}/clip/%{code}/0"] in
  let%bind (response, body) =
    Cohttp_async.Client.post
      ~headers:(Cohttp.Header.of_list [ "Content-Type", "video/mp4" ])
      ~body:(Cohttp_async.Body.of_string clip_bytes)
      uri
  in
  let%bind (_ : string) = Cohttp_async.Body.to_string body in
  (match Cohttp.Response.status response with
   | `OK -> printf "  ✓ clip upload accepted\n%!"
   | status ->
     raise_s [%message "clip upload failed" (status : Cohttp.Code.status_code)]);
  let%bind () =
    Bot.wait_for you ~what:"clip visible in room state" ~f:(fun message ->
      match message with
      | Room_state { players; _ } ->
        (match
           List.exists players ~f:(fun player -> player.slot = 0 && player.has_clip)
         with
         | true -> Some ()
         | false -> None)
      | Joined _ | Level_started _ | Tick _ | Plate_armed _ | Exit_unlocked
      | Failed _ | Level_cleared _ | Game_won _ | Error_message _ -> None)
  in
  let%bind (readback, readback_body) = Cohttp_async.Client.get uri in
  let%bind readback_bytes = Cohttp_async.Body.to_string readback_body in
  (match
     Cohttp.Code.is_success (Cohttp.Code.code_of_status (Cohttp.Response.status readback))
     && String.equal readback_bytes clip_bytes
   with
   | true -> printf "  ✓ clip readback matches\n%!"
   | false -> raise_s [%message "clip readback mismatch"]);
  (* Start and win level 1. *)
  Bot.send you Start_game;
  let%bind () = Bot.wait_for you ~what:"level 1 started" ~f:(expect_level ~level:1) in
  List.iter [ you; pip; kai; mo ] ~f:(fun bot -> Bot.enter_start bot geometry);
  let%bind () = Bot.walk_route you geometry ~route_index:0 in
  let%bind () = Bot.wait_for you ~what:"left plate armed" ~f:(expect_plate ~index:0) in
  let%bind () = Bot.step_aside you in
  let%bind () = Bot.walk_route pip geometry ~route_index:1 in
  let%bind () = Bot.wait_for pip ~what:"right plate armed" ~f:(expect_plate ~index:1) in
  let%bind () = Bot.step_aside pip in
  let%bind () = Bot.walk_route kai geometry ~route_index:2 in
  let%bind () = Bot.wait_for kai ~what:"bottom plate armed" ~f:(expect_plate ~index:2) in
  let%bind () = Bot.step_aside kai in
  let%bind () =
    Bot.wait_for mo ~what:"exit unlocked" ~f:(fun message ->
      match message with
      | Exit_unlocked -> Some ()
      | Joined _ | Room_state _ | Level_started _ | Tick _ | Plate_armed _
      | Failed _ | Level_cleared _ | Game_won _ | Error_message _ -> None)
  in
  let%bind () = Bot.walk_route mo geometry ~route_index:3 in
  let%bind () =
    Bot.wait_for mo ~what:"level 1 cleared by the runner" ~f:(fun message ->
      match message with
      | Level_cleared { level = 1 } -> Some ()
      | Joined _ | Room_state _ | Level_started _ | Tick _ | Plate_armed _
      | Exit_unlocked | Failed _ | Level_cleared _ | Game_won _ | Error_message _ ->
        None)
  in
  let%bind () = Bot.wait_for you ~what:"level 2 began" ~f:(expect_level ~level:2) in
  (* Fail on purpose: ghost in, then march into the HUD. *)
  let geometry2 = Geometry.build_exn (Level_spec.find_exn 2) in
  Bot.enter_start you geometry2;
  let%bind () = Bot.walk_to you ~x:5. ~y:5. in
  let%bind cause =
    Bot.wait_for pip ~what:"everyone saw the fail" ~f:(fun message ->
      match message with
      | Failed { by = 0; cause } -> Some cause
      | Joined _ | Room_state _ | Level_started _ | Tick _ | Plate_armed _
      | Exit_unlocked | Failed _ | Level_cleared _ | Game_won _ | Error_message _ ->
        None)
  in
  printf "  fail cause: %s\n%!" (Sexp.to_string (Protocol.Cause.sexp_of_t cause));
  let%bind () =
    Bot.wait_for you ~what:"level 2 restarted after the prank" ~f:(expect_level ~level:2)
  in
  printf "\nE2E OK — the knot holds.\n%!";
  return ()

let command =
  Command.async
    ~summary:"end-to-end websocket drill against a running Knot Alone server"
    (let%map_open.Command port =
       flag "-port" (optional_with_default 8091 int) ~doc:"INT server port"
     in
     fun () -> run ~port)

let () = Command_unix.run command
