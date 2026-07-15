open! Core
open Knot_engine
module Geometry = Knot_maze.Geometry

(* Scenario harness: a fake cursor per slot, stepped in straight lines well
   under [Room.max_step_px] so only the rules we're probing can fire. *)

let step_px = 24.

module Cursors = struct
  type t = (int, float * float) Hashtbl.t

  let create () : t = Hashtbl.create (module Int)

  let move t room ~slot ~x ~y =
    let from =
      Hashtbl.find t slot
      |> Option.value ~default:(Geometry.Rect.center (Geometry.start_box (Option.value_exn (Room.geometry room))))
    in
    let events = ref [] in
    let rec advance (fx, fy) =
      let remaining = Float.hypot (x -. fx) (y -. fy) in
      let next =
        match Float.( <= ) remaining step_px with
        | true -> x, y
        | false ->
          ( fx +. ((x -. fx) *. step_px /. remaining)
          , fy +. ((y -. fy) *. step_px /. remaining) )
      in
      let nx, ny = next in
      events := !events @ Room.handle_position room ~slot ~x:nx ~y:ny;
      match Float.equal nx x && Float.equal ny y with
      | true -> ()
      | false -> advance next
    in
    advance from;
    Hashtbl.set t ~key:slot ~data:(x, y);
    !events

  let set t ~slot ~at = Hashtbl.set t ~key:slot ~data:at
end

let print_events events =
  List.iter events ~f:(fun event -> print_s [%sexp (event : Room.Event.t)])

let enter_start cursors room ~slot =
  let start_center =
    Geometry.Rect.center (Geometry.start_box (Option.value_exn (Room.geometry room)))
  in
  Cursors.set cursors ~slot ~at:start_center;
  let x, y = start_center in
  print_events (Room.handle_position room ~slot ~x ~y)

let walk_route cursors room ~slot ~route_index =
  let geometry = Option.value_exn (Room.geometry room) in
  let route = (Geometry.routes geometry).(route_index) in
  List.iter route.cells ~f:(fun cell ->
    let x, y = Geometry.cell_center geometry cell in
    print_events (Cursors.move cursors room ~slot ~x ~y))

(* Park off the cell-center lines that later walkers travel: 12 px
   diagonally is still inside a level-1 cell square (half-side 31.5) but
   clear of [Room.bump_distance] from both center lines. Pals do this with
   their own hands in real play; the harness has to do it explicitly. *)
let step_aside cursors room ~slot ~route_index =
  let geometry = Option.value_exn (Room.geometry room) in
  let route = (Geometry.routes geometry).(route_index) in
  let x, y = Geometry.cell_center geometry (List.last_exn route.cells) in
  print_events (Cursors.move cursors room ~slot ~x:(x +. 12.) ~y:(y +. 12.))

let make_full_room () =
  let room = Room.create ~code:"KNOT" in
  List.iter [ "You"; "Pip"; "Kai"; "Mo" ] ~f:(fun name ->
    let _slot, events = Or_error.ok_exn (Room.join room ~name) in
    print_events events);
  room

let%expect_test "four pals arm every plate and clear level 1" =
  let room = make_full_room () in
  print_events (Or_error.ok_exn (Room.start room ~by:0));
  let cursors = Cursors.create () in
  List.iter [ 0; 1; 2; 3 ] ~f:(fun slot -> enter_start cursors room ~slot);
  (* Join order made slots 0,1,2 the platers (left/right/bottom) and Mo the
     runner. Platers go one at a time; the hearth is a safe zone so the
     others idle there without bumping, and each plater steps aside after
     arming so later routes crossing their cell don't collide. *)
  walk_route cursors room ~slot:0 ~route_index:0;
  step_aside cursors room ~slot:0 ~route_index:0;
  walk_route cursors room ~slot:1 ~route_index:1;
  step_aside cursors room ~slot:1 ~route_index:1;
  walk_route cursors room ~slot:2 ~route_index:2;
  step_aside cursors room ~slot:2 ~route_index:2;
  walk_route cursors room ~slot:3 ~route_index:3;
  print_s [%sexp (Room.phase room : Room.Phase.t)];
  print_events (Room.clear_pause_finished room);
  print_s [%sexp (Room.phase room : Room.Phase.t)];
  [%expect {|
    (Room_changed (note ("You wandered in")))
    (Room_changed (note ("Pip wandered in")))
    (Room_changed (note ("Kai wandered in")))
    (Room_changed (note ("Mo wandered in")))
    (Level_started (level 1))
    (Plate_armed (index 0) (by 0))
    (Plate_armed (index 1) (by 1))
    (Plate_armed (index 2) (by 2))
    Exit_unlocked
    (Level_cleared (level 1))
    (Clear_pause (level 1))
    (Level_started (level 2))
    (Playing (level 2))
    |}]

let%expect_test "kissing a wall fails the whole team and the level restarts" =
  let room = make_full_room () in
  print_events (Or_error.ok_exn (Room.start room ~by:0));
  let cursors = Cursors.create () in
  List.iter [ 0; 1; 2; 3 ] ~f:(fun slot -> enter_start cursors room ~slot);
  (* March slot 1 straight into the HUD corner: out of the hearth, through
     whatever wall comes first. *)
  print_events (Cursors.move cursors room ~slot:1 ~x:5. ~y:5.);
  print_s [%sexp (Room.phase room : Room.Phase.t)];
  print_events (Room.prank_finished room);
  print_s [%sexp (Room.phase room : Room.Phase.t)];
  [%expect {|
    (Room_changed (note ("You wandered in")))
    (Room_changed (note ("Pip wandered in")))
    (Room_changed (note ("Kai wandered in")))
    (Room_changed (note ("Mo wandered in")))
    (Level_started (level 1))
    (Failed (by 1) (cause Wall_kiss))
    (Prank_pause (level 1) (by 1))
    (Level_started (level 1))
    (Playing (level 1))
    |}]

let%expect_test "teleporting counts as a wall kiss" =
  let room = make_full_room () in
  print_events (Or_error.ok_exn (Room.start room ~by:0));
  let cursors = Cursors.create () in
  enter_start cursors room ~slot:0;
  let geometry = Option.value_exn (Room.geometry room) in
  let x, y = Geometry.Rect.center (Geometry.start_box geometry) in
  (* One raw update far beyond max_step_px — no stepping harness here. *)
  print_events (Room.handle_position room ~slot:0 ~x:(x +. 100.) ~y);
  [%expect {|
    (Room_changed (note ("You wandered in")))
    (Room_changed (note ("Pip wandered in")))
    (Room_changed (note ("Kai wandered in")))
    (Room_changed (note ("Mo wandered in")))
    (Level_started (level 1))
    (Failed (by 0) (cause Teleport_jump))
    |}]

let%expect_test "leaving the window while live fails the team" =
  let room = make_full_room () in
  print_events (Or_error.ok_exn (Room.start room ~by:0));
  let cursors = Cursors.create () in
  enter_start cursors room ~slot:2;
  print_events (Room.handle_window_left room ~slot:2);
  (* Ghosts (never entered START) can leave freely. *)
  print_events (Room.handle_window_left room ~slot:3);
  [%expect {|
    (Room_changed (note ("You wandered in")))
    (Room_changed (note ("Pip wandered in")))
    (Room_changed (note ("Kai wandered in")))
    (Room_changed (note ("Mo wandered in")))
    (Level_started (level 1))
    (Failed (by 2) (cause Window_left))
    |}]

let%expect_test "bumping a pal in a corridor fails the team" =
  let room = make_full_room () in
  print_events (Or_error.ok_exn (Room.start room ~by:0));
  let cursors = Cursors.create () in
  List.iter [ 0; 1 ] ~f:(fun slot -> enter_start cursors room ~slot);
  let geometry = Option.value_exn (Room.geometry room) in
  let route = (Geometry.routes geometry).(0) in
  let first_corridor_cell = List.nth_exn route.cells 1 in
  let x, y = Geometry.cell_center geometry first_corridor_cell in
  (* Slot 0 parks just outside the hearth; slot 1 walks into them. *)
  print_events (Cursors.move cursors room ~slot:0 ~x ~y);
  print_events (Cursors.move cursors room ~slot:1 ~x ~y);
  print_s [%sexp (Room.phase room : Room.Phase.t)];
  [%expect {|
    (Room_changed (note ("You wandered in")))
    (Room_changed (note ("Pip wandered in")))
    (Room_changed (note ("Kai wandered in")))
    (Room_changed (note ("Mo wandered in")))
    (Level_started (level 1))
    (Failed (by 1) (cause (Bumped (other_slot 0))))
    (Prank_pause (level 1) (by 1))
    |}]

let%expect_test "solo is classic scary maze: plates auto-arm, runner escapes" =
  let room = Room.create ~code:"SOLO" in
  let _slot, events = Or_error.ok_exn (Room.join room ~name:"") in
  print_events events;
  print_events (Or_error.ok_exn (Room.set_classic room ~by:0 ~enabled:false));
  print_events (Or_error.ok_exn (Room.start room ~by:0));
  let cursors = Cursors.create () in
  enter_start cursors room ~slot:0;
  walk_route cursors room ~slot:0 ~route_index:3;
  print_s [%sexp (Room.phase room : Room.Phase.t)];
  [%expect {|
    (Room_changed (note ("You wandered in")))
    (Room_changed (note ()))
    (Level_started (level 1))
    Exit_unlocked
    (Level_cleared (level 1))
    (Clear_pause (level 1))
    |}]

let%expect_test "classic mode springs the level-10 final pinch" =
  let room = Room.create ~code:"TRAP" in
  let _slot, events = Or_error.ok_exn (Room.join room ~name:"Mark") in
  print_events events;
  print_events (Or_error.ok_exn (Room.set_start_level room ~by:0 ~level:10));
  print_events (Or_error.ok_exn (Room.start room ~by:0));
  let cursors = Cursors.create () in
  enter_start cursors room ~slot:0;
  (* The exit route crosses its own final pinch; classic mode is on by
     default, so the walk ends in the trap no matter how careful. *)
  walk_route cursors room ~slot:0 ~route_index:3;
  print_s [%sexp (Room.phase room : Room.Phase.t)];
  [%expect {|
    (Room_changed (note ("Mark wandered in")))
    (Room_changed (note ()))
    (Level_started (level 10))
    Exit_unlocked
    (Failed (by 0) (cause Classic_pinch))
    (Gotcha (by 0))
    |}]

let%expect_test "with classic off, the needle is honestly beatable" =
  let room = Room.create ~code:"FAIR" in
  let _slot, events = Or_error.ok_exn (Room.join room ~name:"Mark") in
  print_events events;
  print_events (Or_error.ok_exn (Room.set_classic room ~by:0 ~enabled:false));
  print_events (Or_error.ok_exn (Room.set_start_level room ~by:0 ~level:10));
  print_events (Or_error.ok_exn (Room.start room ~by:0));
  let cursors = Cursors.create () in
  enter_start cursors room ~slot:0;
  walk_route cursors room ~slot:0 ~route_index:3;
  print_s [%sexp (Room.phase room : Room.Phase.t)];
  [%expect {|
    (Room_changed (note ("Mark wandered in")))
    (Room_changed (note ()))
    (Room_changed (note ()))
    (Level_started (level 10))
    Exit_unlocked
    (Level_cleared (level 10))
    (Game_won (fail_count 0))
    Won
    |}]

let%expect_test "leaving mid-game aborts to the lobby; host controls are guarded" =
  let room = make_full_room () in
  print_events (Or_error.ok_exn (Room.start room ~by:0));
  print_events (Room.leave room ~slot:2);
  print_s [%sexp (Room.phase room : Room.Phase.t)];
  (* Slot 1 is not the host. *)
  print_s [%sexp (Room.start room ~by:1 |> Or_error.is_ok : bool)];
  (* Host bails, badge migrates to the lowest seated slot. *)
  print_events (Room.leave room ~slot:0);
  print_s [%sexp (Room.host room : int option)];
  [%expect {|
    (Room_changed (note ("You wandered in")))
    (Room_changed (note ("Pip wandered in")))
    (Room_changed (note ("Kai wandered in")))
    (Room_changed (note ("Mo wandered in")))
    (Level_started (level 1))
    (Room_changed (note ("Kai left mid-maze \226\128\148 back to the lobby")))
    Lobby
    false
    (Room_changed (note ("You left")))
    (1)
    |}]
