open! Core
module Geometry = Knot_maze.Geometry
module Level_spec = Knot_maze.Level_spec
module Protocol = Knot_protocol.Protocol

let max_step_px = 40.
let bump_distance = 2. *. Geometry.dot_radius
let collision_sample_spacing = 4.
let max_name_length = 12

module Event = struct
  type t =
    | Room_changed of { note : string option }
    | Level_started of { level : int }
    | Plate_armed of
        { index : int
        ; by : int
        }
    | Exit_unlocked
    | Failed of
        { by : int
        ; cause : Protocol.Cause.t
        }
    | Level_cleared of { level : int }
    | Game_won of { fail_count : int }
  [@@deriving sexp_of]
end

module Phase = struct
  type t =
    | Lobby
    | Playing of { level : int }
    | Prank_pause of
        { level : int
        ; by : int
        }
    | Clear_pause of { level : int }
    | Won
    | Gotcha of { by : int }
  [@@deriving sexp_of]
end

module Player = struct
  type t =
    { slot : int
    ; join_order : int
    ; name : string
    ; mutable clip_version : int
    ; mutable x : float
    ; mutable y : float
    ; mutable has_position : bool
    ; mutable is_live : bool
    }
  [@@deriving sexp_of]
end

module Roles = struct
  type t =
    { runner : int option
    ; plate_owners : int option array
    }
  [@@deriving sexp_of]

  let empty = { runner = None; plate_owners = [| None; None; None |] }
end

type t =
  { code : string
  ; mutable classic_enabled : bool
  ; mutable start_level : int
  ; mutable expected_pals : int
  ; mutable phase : Phase.t
  ; players : Player.t option array
  ; mutable join_counter : int
  ; mutable geometry : (Geometry.t option[@sexp.opaque])
  ; mutable roles : Roles.t
  ; armed : bool array
  ; mutable fail_count : int
  }
[@@deriving sexp_of]

let plate_count = 3

let create ~code =
  { code
  ; classic_enabled = true
  ; start_level = 1
  ; expected_pals = Protocol.Pals.count
  ; phase = Lobby
  ; players = Array.create ~len:Protocol.Pals.count None
  ; join_counter = 0
  ; geometry = None
  ; roles = Roles.empty
  ; armed = Array.create ~len:plate_count false
  ; fail_count = 0
  }

let code t = t.code
let phase t = t.phase

let is_playing t =
  match t.phase with
  | Playing _ -> true
  | Lobby | Prank_pause _ | Clear_pause _ | Won | Gotcha _ -> false

let geometry t = t.geometry
let seated t = Array.to_list t.players |> List.filter_opt

let host t =
  seated t |> List.map ~f:(fun player -> player.Player.slot) |> List.min_elt ~compare:Int.compare

(* Last joiner runs; earlier joiners take plates left/right/bottom in join
   order; plates beyond the plater count stay unowned and auto-arm. *)
let compute_roles t =
  let by_join_order =
    seated t
    |> List.sort ~compare:(fun a b -> Int.compare a.Player.join_order b.Player.join_order)
  in
  match List.last by_join_order with
  | None -> Roles.empty
  | Some runner ->
    let platers = List.drop_last_exn by_join_order in
    { Roles.runner = Some runner.slot
    ; plate_owners =
        Array.init plate_count ~f:(fun index ->
          Option.map (List.nth platers index) ~f:(fun player -> player.Player.slot))
    }

let require_host t ~slot =
  match host t with
  | Some host_slot when host_slot = slot -> Ok ()
  | Some _ | None ->
    Or_error.error_s [%message "only the host can do that" (slot : int)]

let reset_to_lobby t =
  t.phase <- Lobby;
  t.geometry <- None;
  t.roles <- Roles.empty;
  Array.fill t.armed ~pos:0 ~len:plate_count false

let join t ~name =
  match t.phase with
  | Playing _ | Prank_pause _ | Clear_pause _ | Won | Gotcha _ ->
    Or_error.error_s [%message "a game is already running in this room"]
  | Lobby ->
    let seated_count = List.length (seated t) in
    (match seated_count >= t.expected_pals with
     | true -> Or_error.error_s [%message "the room is full" (t.expected_pals : int)]
     | false ->
       (match Array.findi t.players ~f:(fun _ player -> Option.is_none player) with
        | None -> Or_error.error_s [%message "the room is full"]
        | Some (slot, _) ->
          let name =
            match String.strip name with
            | "" -> Protocol.Pals.canonical_name ~slot
            | stripped -> String.prefix stripped max_name_length
          in
          t.players.(slot)
          <- Some
               { Player.slot
               ; join_order = t.join_counter
               ; name
               ; clip_version = 0
               ; x = 0.
               ; y = 0.
               ; has_position = false
               ; is_live = false
               };
          t.join_counter <- t.join_counter + 1;
          Ok (slot, [ Event.Room_changed { note = Some [%string "%{name} wandered in"] } ])))

let leave t ~slot =
  match t.players.(slot) with
  | None -> []
  | Some player ->
    t.players.(slot) <- None;
    let name = player.Player.name in
    (match t.phase with
     | Lobby | Won | Gotcha _ ->
       [ Event.Room_changed { note = Some [%string "%{name} left"] } ]
     | Playing _ | Prank_pause _ | Clear_pause _ ->
       reset_to_lobby t;
       [ Event.Room_changed
           { note = Some [%string "%{name} left mid-maze — back to the lobby"] }
       ])

(* Broadcasting [Room_changed] outside the lobby would strand clients: they
   treat every [Room_state] as "we are back in the lobby". Uploads landing
   mid-game (only possible with a hand-rolled client) still bump the
   version; pals just learn about it at the next lobby. *)
let clip_uploaded t ~slot =
  match t.players.(slot) with
  | None -> []
  | Some player ->
    player.clip_version <- player.clip_version + 1;
    let name = player.name in
    (match t.phase with
     | Lobby ->
       [ Event.Room_changed { note = Some [%string "%{name} loaded a prank clip"] } ]
     | Playing _ | Prank_pause _ | Clear_pause _ | Won | Gotcha _ -> [])

let begin_level t level =
  let spec = Level_spec.find_exn level in
  t.geometry <- Some (Geometry.build_exn spec);
  t.roles <- compute_roles t;
  Array.iteri t.armed ~f:(fun index _ ->
    t.armed.(index) <- Option.is_none t.roles.plate_owners.(index));
  List.iter (seated t) ~f:(fun player -> player.Player.is_live <- false);
  t.phase <- Playing { level };
  let started = [ Event.Level_started { level } ] in
  (match Array.for_all t.armed ~f:Fn.id with
   | true -> started @ [ Event.Exit_unlocked ]
   | false -> started)

let start t ~by =
  let open Or_error.Let_syntax in
  let%bind () = require_host t ~slot:by in
  match t.phase with
  | Playing _ | Prank_pause _ | Clear_pause _ | Won | Gotcha _ ->
    Or_error.error_s [%message "the game is already running"]
  | Lobby ->
    (match List.is_empty (seated t) with
     | true -> Or_error.error_s [%message "nobody is in the room"]
     | false -> return (begin_level t t.start_level))

(* Lobby-only for the same reason as {!clip_uploaded}: [Room_state]
   broadcasts must imply "the room is in the lobby". *)
let require_lobby t =
  match t.phase with
  | Lobby -> Ok ()
  | Playing _ | Prank_pause _ | Clear_pause _ | Won | Gotcha _ ->
    Or_error.error_s [%message "only available in the lobby"]

let set_classic t ~by ~enabled =
  let open Or_error.Let_syntax in
  let%bind () = require_host t ~slot:by in
  let%bind () = require_lobby t in
  t.classic_enabled <- enabled;
  return [ Event.Room_changed { note = None } ]

let set_start_level t ~by ~level =
  let open Or_error.Let_syntax in
  let%bind () = require_host t ~slot:by in
  let%bind () = require_lobby t in
  match level >= 1 && level <= Level_spec.max_level with
  | false -> Or_error.error_s [%message "no such level" (level : int)]
  | true ->
    t.start_level <- level;
    return [ Event.Room_changed { note = None } ]

let set_expected_pals t ~by ~count =
  let open Or_error.Let_syntax in
  let%bind () = require_host t ~slot:by in
  let%bind () = require_lobby t in
  let seated_count = List.length (seated t) in
  match count >= 1 && count <= Protocol.Pals.count && count >= seated_count with
  | false -> Or_error.error_s [%message "bad pal count" (count : int) (seated_count : int)]
  | true ->
    t.expected_pals <- count;
    return [ Event.Room_changed { note = None } ]

let distance ~from:(x0, y0) ~to_:(x1, y1) = Float.hypot (x1 -. x0) (y1 -. y0)

(* Every rule that asks "did the cursor touch X this tick?" must look at the
   whole swept segment, not just the endpoint — at 30 Hz a legal-speed step
   can be 40 px while a pinch doorway is 5 px, so endpoint checks would let
   pals skip through walls, over plates, and (worst of all) past the classic
   trap that is supposed to fire regardless of input. *)
let segment_points ~from:(x0, y0) ~to_:(x1, y1) =
  let length = distance ~from:(x0, y0) ~to_:(x1, y1) in
  let samples =
    Int.max 1 (Int.of_float (Float.round_up (length /. collision_sample_spacing)))
  in
  List.init samples ~f:(fun k ->
    let fraction = Float.of_int (k + 1) /. Float.of_int samples in
    x0 +. ((x1 -. x0) *. fraction), y0 +. ((y1 -. y0) *. fraction))

let swept_into points box =
  List.exists points ~f:(fun (x, y) -> Geometry.Rect.contains box ~x ~y)

let fail t ~by ~cause ~level =
  t.fail_count <- t.fail_count + 1;
  (match cause with
   | Protocol.Cause.Classic_pinch -> t.phase <- Gotcha { by }
   | Wall_kiss | Teleport_jump | Window_left | Bumped _ ->
     t.phase <- Prank_pause { level; by });
  [ Event.Failed { by; cause } ]

let arm_touched_plates t geometry ~slot ~swept =
  let plate_boxes = Geometry.plate_boxes geometry in
  List.init plate_count ~f:Fn.id
  |> List.concat_map ~f:(fun index ->
    let owns = [%equal: int option] t.roles.plate_owners.(index) (Some slot) in
    match
      (not t.armed.(index)) && owns && swept_into swept plate_boxes.(index)
    with
    | false -> []
    | true ->
      t.armed.(index) <- true;
      let unlocked =
        match Array.for_all t.armed ~f:Fn.id with
        | true -> [ Event.Exit_unlocked ]
        | false -> []
      in
      Event.Plate_armed { index; by = slot } :: unlocked)

let check_exit t geometry ~slot ~swept ~level =
  let all_armed = Array.for_all t.armed ~f:Fn.id in
  let is_runner = [%equal: int option] t.roles.runner (Some slot) in
  match all_armed && is_runner && swept_into swept (Geometry.exit_box geometry) with
  | false -> []
  | true ->
    (match level = Level_spec.max_level with
     | true ->
       t.phase <- Won;
       [ Event.Level_cleared { level }; Event.Game_won { fail_count = t.fail_count } ]
     | false ->
       t.phase <- Clear_pause { level };
       [ Event.Level_cleared { level } ])

let bumped_pal t ~slot ~x ~y ~start_box =
  let self_in_start = Geometry.Rect.contains start_box ~x ~y in
  match self_in_start with
  | true -> None
  | false ->
    seated t
    |> List.find_map ~f:(fun (other : Player.t) ->
      let is_candidate =
        other.slot <> slot
        && other.is_live
        && other.has_position
        && not (Geometry.Rect.contains start_box ~x:other.x ~y:other.y)
      in
      match
        is_candidate
        && Float.( <= ) (distance ~from:(x, y) ~to_:(other.x, other.y)) bump_distance
      with
      | true -> Some other.slot
      | false -> None)

let handle_position t ~slot ~x ~y =
  match t.phase with
  | Lobby | Prank_pause _ | Clear_pause _ | Won | Gotcha _ -> []
  | Playing { level } ->
    (match t.players.(slot) with
     | None -> []
     | Some player ->
       let geometry = Option.value_exn t.geometry in
       let previous =
         match player.has_position with
         | true -> Some (player.x, player.y)
         | false -> None
       in
       player.x <- x;
       player.y <- y;
       player.has_position <- true;
       (match player.is_live with
        | false ->
          (match Geometry.Rect.contains (Geometry.start_box geometry) ~x ~y with
           | true ->
             player.is_live <- true;
             []
           | false -> [])
        | true ->
          let previous = Option.value previous ~default:(x, y) in
          let step = distance ~from:previous ~to_:(x, y) in
          (match Float.( > ) step max_step_px with
           | true -> fail t ~by:slot ~cause:Teleport_jump ~level
           | false ->
             let swept = segment_points ~from:previous ~to_:(x, y) in
             (match
                List.for_all swept ~f:(fun (x, y) ->
                  Geometry.is_legal_point geometry ~x ~y)
              with
              | false -> fail t ~by:slot ~cause:Wall_kiss ~level
              | true ->
                let in_classic_trap =
                  t.classic_enabled
                  && List.exists
                       (Geometry.final_pinch_boxes geometry)
                       ~f:(swept_into swept)
                in
                (match in_classic_trap with
                 | true -> fail t ~by:slot ~cause:Classic_pinch ~level
                 | false ->
                   (match
                      bumped_pal
                        t
                        ~slot
                        ~x
                        ~y
                        ~start_box:(Geometry.start_box geometry)
                    with
                    | Some other_slot ->
                      fail t ~by:slot ~cause:(Bumped { other_slot }) ~level
                    | None ->
                      arm_touched_plates t geometry ~slot ~swept
                      @ check_exit t geometry ~slot ~swept ~level))))))

let handle_window_left t ~slot =
  match t.phase with
  | Lobby | Prank_pause _ | Clear_pause _ | Won | Gotcha _ -> []
  | Playing { level } ->
    (match t.players.(slot) with
     | None -> []
     | Some player ->
       (match player.is_live with
        | false -> []
        | true -> fail t ~by:slot ~cause:Window_left ~level))

let prank_finished t =
  match t.phase with
  | Prank_pause { level; by = _ } -> begin_level t level
  | Lobby | Playing _ | Clear_pause _ | Won | Gotcha _ -> []

let clear_pause_finished t =
  match t.phase with
  | Clear_pause { level } -> begin_level t (level + 1)
  | Lobby | Playing _ | Prank_pause _ | Won | Gotcha _ -> []

let return_to_lobby t ~by =
  let open Or_error.Let_syntax in
  let%bind () = require_host t ~slot:by in
  match t.phase with
  | Lobby -> return []
  | Playing _ | Prank_pause _ | Clear_pause _ | Won | Gotcha _ ->
    reset_to_lobby t;
    return [ Event.Room_changed { note = None } ]

let room_info t ~note : Protocol.Room_info.t =
  let players =
    seated t
    |> List.map ~f:(fun (player : Player.t) ->
      { Protocol.Player_info.slot = player.slot
      ; name = player.name
      ; has_clip = player.clip_version > 0
      ; clip_version = player.clip_version
      })
  in
  let roles =
    match t.phase with
    | Lobby | Won | Gotcha _ -> compute_roles t
    | Playing _ | Prank_pause _ | Clear_pause _ -> t.roles
  in
  { Protocol.Room_info.players
  ; host = host t
  ; classic_enabled = t.classic_enabled
  ; start_level = t.start_level
  ; expected_pals = t.expected_pals
  ; runner = roles.runner
  ; plate_owners = Array.to_list roles.plate_owners
  ; note
  }

let tick t =
  match t.phase with
  | Lobby | Prank_pause _ | Clear_pause _ | Won | Gotcha _ -> None
  | Playing _ ->
    let pals =
      seated t
      |> List.filter_map ~f:(fun (player : Player.t) ->
        match player.has_position with
        | false -> None
        | true ->
          Some
            { Protocol.Pal_position.slot = player.slot
            ; x = player.x
            ; y = player.y
            ; is_live = player.is_live
            })
    in
    Some (Protocol.Server_to_client.Tick { pals; armed = Array.to_list t.armed })
