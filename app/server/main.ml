(* Knot Alone's server: websockets around the pure [Knot_engine.Room]. This
   file owns only IO — sockets, the 30 Hz tick loop, prank/clear timers,
   clip bytes and static files. Every game rule lives in the engine.

   The design spec suggests Dream for the server; on this repo's OxCaml
   switch Dream's dependencies (digestif, hpack, unstrctrd) do not compile,
   so the server speaks websockets through Jane Street's
   [Cohttp_async_websocket] instead — which also keeps the codebase on
   Async per CLAUDE.md. The wire protocol and client are unaffected.

   Timer discipline: [Room_entry.epoch] increments whenever any events are
   handled; a scheduled callback captures the epoch at creation and aborts
   if it changed, so a room that moved on (player left, host bailed) can
   never be resurrected by a stale timer. *)

open! Core
open! Async
module Room = Knot_engine.Room
module Protocol = Knot_protocol.Protocol
module Body = Cohttp_async.Body
module Cohttp_server = Cohttp_async.Server

let port_env_var = "PORT"
let default_port = 8080
let max_clip_bytes = 15 * 1024 * 1024
let room_code_length = 4

(* No I, L, O: room codes get read aloud across a couch. *)
let room_code_alphabet = "ABCDEFGHJKMNPQRSTUVWXYZ"

module Room_entry = struct
  type t =
    { room : Room.t
    ; mutable clients : string Pipe.Writer.t list (* one per connected pal *)
    ; clips : (string * string) Hashtbl.M(Int).t (* slot -> (mime, bytes) *)
    ; mutable epoch : int
    ; mutable ticking : bool
    }

  let create ~code =
    { room = Room.create ~code
    ; clients = []
    ; clips = Hashtbl.create (module Int)
    ; epoch = 0
    ; ticking = false
    }
end

let rooms : Room_entry.t Hashtbl.M(String).t = Hashtbl.create (module String)

let fresh_room_code () =
  let random_code () =
    String.init room_code_length ~f:(fun _ ->
      room_code_alphabet.[Random.int (String.length room_code_alphabet)])
  in
  let rec unique () =
    let code = random_code () in
    match Hashtbl.mem rooms code with
    | true -> unique ()
    | false -> code
  in
  unique ()

let send_to to_client text =
  match Pipe.is_closed to_client with
  | true -> ()
  | false -> Pipe.write_without_pushback to_client text

let broadcast (entry : Room_entry.t) message =
  let text = Protocol.Server_to_client.to_wire message in
  List.iter entry.clients ~f:(fun to_client -> send_to to_client text)

let rec handle_events (entry : Room_entry.t) (events : Room.Event.t list) =
  match events with
  | [] -> ()
  | _ :: _ ->
    entry.epoch <- entry.epoch + 1;
    List.iter events ~f:(handle_event entry)

and handle_event entry (event : Room.Event.t) =
  match event with
  | Room_changed { note } ->
    broadcast entry (Room_state (Room.room_info entry.room ~note))
  | Level_started { level } ->
    ensure_ticker entry;
    broadcast entry (Level_started { level })
  | Plate_armed { index; by } -> broadcast entry (Plate_armed { index; by })
  | Exit_unlocked -> broadcast entry Exit_unlocked
  | Failed { by; cause } ->
    broadcast entry (Failed { by; cause });
    (match cause with
     | Classic_pinch ->
       (* The gotcha screen holds until the host returns the room. *)
       ()
     | Wall_kiss | Teleport_jump | Window_left | Bumped _ ->
       schedule
         entry
         ~seconds:Protocol.Timing.restart_delay_seconds
         ~f:Room.prank_finished)
  | Level_cleared { level } ->
    broadcast entry (Level_cleared { level });
    (* After a level-10 clear the phase is [Won] and this fizzles. *)
    schedule entry ~seconds:Protocol.Timing.clear_pause_seconds ~f:Room.clear_pause_finished
  | Game_won { fail_count } -> broadcast entry (Game_won { fail_count })

and schedule entry ~seconds ~f =
  let epoch = entry.Room_entry.epoch in
  don't_wait_for
    (let%bind () = Clock_ns.after (Time_ns.Span.of_sec seconds) in
     (match entry.epoch = epoch with
      | false -> ()
      | true -> handle_events entry (f entry.room));
     return ())

and ensure_ticker entry =
  match entry.Room_entry.ticking with
  | true -> ()
  | false ->
    entry.ticking <- true;
    let period = Time_ns.Span.of_sec (1. /. Protocol.Timing.tick_hz) in
    don't_wait_for
      (Deferred.repeat_until_finished () (fun () ->
         match Room.tick entry.room with
         | None ->
           entry.ticking <- false;
           return (`Finished ())
         | Some message ->
           broadcast entry message;
           let%bind () = Clock_ns.after period in
           return (`Repeat ())))

let reply to_client message =
  match Pipe.is_closed to_client with
  | true -> ()
  | false ->
    Pipe.write_without_pushback to_client (Protocol.Server_to_client.to_wire message)

let reply_error to_client error =
  reply to_client (Error_message { message = Error.to_string_hum error })

let handle_result entry to_client result =
  match result with
  | Ok events -> handle_events entry events
  | Error error -> reply_error to_client error

let seat_client to_client ~code ~name =
  match Hashtbl.find rooms (String.uppercase code) with
  | None -> `No_such_room
  | Some entry ->
    (match Room.join entry.room ~name with
     | Error error -> `Rejected error
     | Ok (slot, events) ->
       entry.clients <- to_client :: entry.clients;
       `Seated (entry, slot, events))

let drop_client (entry : Room_entry.t) to_client ~slot =
  entry.clients
  <- List.filter entry.clients ~f:(fun client -> not (phys_equal client to_client));
  handle_events entry (Room.leave entry.room ~slot);
  match List.is_empty entry.clients with
  | true -> Hashtbl.remove rooms (Room.code entry.room)
  | false -> ()

let websocket_handler ~inet:_ ~subprotocol:_ (_ : Cohttp.Request.t) =
  return
    (Cohttp_async_websocket.Server.On_connection.create (fun websocket ->
       let from_client, to_client = Websocket.pipes websocket in
       let session : (Room_entry.t * int) option ref = ref None in
       let dispatch (message : Protocol.Client_to_server.t) =
         match !session with
         | None ->
           (match message with
            | Create_room { name } ->
              let code = fresh_room_code () in
              Hashtbl.set rooms ~key:code ~data:(Room_entry.create ~code);
              (match seat_client to_client ~code ~name with
               | `No_such_room | `Rejected _ ->
                 reply
                   to_client
                   (Error_message { message = "could not create the room" })
               | `Seated (entry, slot, events) ->
                 session := Some (entry, slot);
                 reply to_client (Joined { code; you = slot });
                 handle_events entry events)
            | Join_room { code; name } ->
              (match seat_client to_client ~code ~name with
               | `No_such_room ->
                 reply to_client (Error_message { message = "no room with that code" })
               | `Rejected error -> reply_error to_client error
               | `Seated (entry, slot, events) ->
                 session := Some (entry, slot);
                 reply
                   to_client
                   (Joined { code = Room.code entry.room; you = slot });
                 handle_events entry events)
            | Start_game
            | Set_classic _
            | Set_start_level _
            | Set_expected_pals _
            | Position _
            | Window_left
            | Return_to_lobby ->
              reply to_client (Error_message { message = "join a room first" }))
         | Some (entry, slot) ->
           (match message with
            | Create_room _ | Join_room _ ->
              reply to_client (Error_message { message = "already in a room" })
            | Start_game -> handle_result entry to_client (Room.start entry.room ~by:slot)
            | Set_classic { enabled } ->
              handle_result entry to_client (Room.set_classic entry.room ~by:slot ~enabled)
            | Set_start_level { level } ->
              handle_result
                entry
                to_client
                (Room.set_start_level entry.room ~by:slot ~level)
            | Set_expected_pals { count } ->
              handle_result
                entry
                to_client
                (Room.set_expected_pals entry.room ~by:slot ~count)
            | Position { x; y } ->
              handle_events entry (Room.handle_position entry.room ~slot ~x ~y)
            | Window_left ->
              handle_events entry (Room.handle_window_left entry.room ~slot)
            | Return_to_lobby ->
              handle_result entry to_client (Room.return_to_lobby entry.room ~by:slot))
       in
       let%bind () =
         Pipe.iter_without_pushback from_client ~f:(fun text ->
           match Protocol.Client_to_server.of_wire text with
           | Error error -> reply_error to_client error
           | Ok message -> dispatch message)
       in
       (match !session with
        | None -> ()
        | Some (entry, slot) -> drop_client entry to_client ~slot);
       return ()))

(* --- Static files and clip storage --------------------------------- *)

let read_file path =
  let channel = Stdlib.open_in_bin path in
  let length = Stdlib.in_channel_length channel in
  let contents = Stdlib.really_input_string channel length in
  Stdlib.close_in channel;
  contents

let static_dir =
  lazy
    (let has_index dir = Stdlib.Sys.file_exists (Filename.concat dir "index.html") in
     let rec search dir depth =
       let candidate = Filename.concat dir "static" in
       match has_index candidate with
       | true -> Some candidate
       | false ->
         (match depth with
          | 0 -> None
          | _ -> search (Filename.dirname dir) (depth - 1))
     in
     let from_exe () = search (Filename.dirname Stdlib.Sys.executable_name) 6 in
     match search (Stdlib.Sys.getcwd ()) 4 with
     | Some dir -> dir
     | None ->
       (match from_exe () with
        | Some dir -> dir
        | None -> failwith "cannot locate static/ (run from the repo root)"))

let static_file name = Filename.concat (force static_dir) name

let client_js_path () =
  let in_static = static_file "client.js" in
  match Stdlib.Sys.file_exists in_static with
  | true -> in_static
  | false ->
    (* Fall back to dune's output so a plain [dune exec] works too. *)
    let repo_root = Filename.dirname (force static_dir) in
    Filename.concat repo_root "_build/default/app/client/main.bc.js"

let respond ?(status = `OK) ~content_type body =
  Cohttp_server.respond_string
    ~headers:(Cohttp.Header.of_list [ "Content-Type", content_type ])
    ~status
    body

let respond_file ~content_type path =
  match Stdlib.Sys.file_exists path with
  | false -> respond ~status:`Not_found ~content_type:"text/plain" "not found"
  | true -> respond ~content_type (read_file path)

let clip_target ~code ~slot =
  match Hashtbl.find rooms (String.uppercase code), Int.of_string_opt slot with
  | Some entry, Some slot -> Some (entry, slot)
  | None, _ | _, None -> None

let serve_clip ~code ~slot =
  match clip_target ~code ~slot with
  | None -> respond ~status:`Not_found ~content_type:"text/plain" "no such room"
  | Some (entry, slot) ->
    (match Hashtbl.find entry.clips slot with
     | None -> respond ~status:`Not_found ~content_type:"text/plain" "no clip for that pal"
     | Some (mime, bytes) ->
       Cohttp_server.respond_string
         ~headers:
           (Cohttp.Header.of_list [ "Content-Type", mime; "Cache-Control", "no-store" ])
         bytes)

let upload_clip ~body ~request ~code ~slot =
  match clip_target ~code ~slot with
  | None -> respond ~status:`Not_found ~content_type:"text/plain" "no such room"
  | Some (entry, slot) ->
    let content_type =
      Option.value
        (Cohttp.Header.get (Cohttp.Request.headers request) "content-type")
        ~default:""
    in
    (match String.is_prefix content_type ~prefix:"video/" with
     | false ->
       respond
         ~status:`Unsupported_media_type
         ~content_type:"text/plain"
         "clips must be video/*"
     | true ->
       let%bind bytes = Body.to_string body in
       (match String.length bytes > max_clip_bytes with
        | true ->
          respond
            ~status:`Request_entity_too_large
            ~content_type:"text/plain"
            "15 MB max"
        | false ->
          Hashtbl.set entry.clips ~key:slot ~data:(content_type, bytes);
          handle_events entry (Room.clip_uploaded entry.room ~slot);
          respond ~content_type:"text/plain" "ok"))

let http_handler ~body (_ : Socket.Address.Inet.t) (request : Cohttp.Request.t) =
  let path =
    Cohttp.Request.resource request
    |> String.lsplit2 ~on:'?'
    |> Option.value_map
         ~default:(Cohttp.Request.resource request)
         ~f:(fun (path, _query) -> path)
  in
  let segments = String.split path ~on:'/' |> List.filter ~f:(Fn.non String.is_empty) in
  match Cohttp.Request.meth request, segments with
  | `GET, [] -> respond_file ~content_type:"text/html" (static_file "index.html")
  | `GET, [ "style.css" ] ->
    respond_file ~content_type:"text/css" (static_file "style.css")
  | `GET, [ "client.js" ] ->
    respond_file ~content_type:"application/javascript" (client_js_path ())
  | `GET, [ "clip"; code; slot ] -> serve_clip ~code ~slot
  | `POST, [ "clip"; code; slot ] -> upload_clip ~body ~request ~code ~slot
  | (`GET | `POST | `HEAD | `DELETE | `PATCH | `PUT | `OPTIONS | `TRACE | `CONNECT | `Other _), _
    -> respond ~status:`Not_found ~content_type:"text/plain" "not found"

let serve ~port =
  let handler =
    Cohttp_async_websocket.Server.create ~non_ws_request:http_handler websocket_handler
  in
  let%bind (_ : (Socket.Address.Inet.t, int) Cohttp_server.t) =
    Cohttp_server.create_expert
      ~on_handler_error:`Ignore
      (Tcp.Where_to_listen.of_port port)
      handler
  in
  printf "Knot Alone is listening on http://0.0.0.0:%d\n%!" port;
  Deferred.never ()

let command =
  Command.async
    ~summary:"Knot Alone — cozy co-op maze server"
    (let%map_open.Command port =
       flag
         "-port"
         (optional int)
         ~doc:"INT port to listen on (default: $PORT or 8080)"
     in
     fun () ->
       let port =
         match port with
         | Some port -> port
         | None ->
           (match Stdlib.Sys.getenv_opt port_env_var with
            | Some value -> Int.of_string value
            | None -> default_port)
       in
       Random.self_init ();
       serve ~port)

let () = Command_unix.run command
