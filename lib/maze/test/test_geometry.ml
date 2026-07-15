open! Core
open Knot_maze

let build level = Geometry.build_exn (Level_spec.find_exn level)

(* Fine-grained legality sweep along a polyline; 2 px spacing is well under
   the engine's 4 px collision sampling, so if this passes, an engine walk
   along cell centers can never brush a wall. *)
let polyline_is_legal geometry points =
  let sample_spacing = 2. in
  let rec check = function
    | [] | [ _ ] -> true
    | (x0, y0) :: ((x1, y1) :: _ as rest) ->
      let length = Float.hypot (x1 -. x0) (y1 -. y0) in
      let samples = Int.max 1 (Int.of_float (Float.round_up (length /. sample_spacing))) in
      let leg_ok =
        List.for_all
          (List.init (samples + 1) ~f:(fun k -> Float.of_int k /. Float.of_int samples))
          ~f:(fun fraction ->
            Geometry.is_legal_point
              geometry
              ~x:(x0 +. ((x1 -. x0) *. fraction))
              ~y:(y0 +. ((y1 -. y0) *. fraction)))
      in
      leg_ok && check rest
  in
  check points

let route_polyline geometry (route : Geometry.Route.t) =
  List.map route.cells ~f:(Geometry.cell_center geometry)

let%expect_test "all ten levels build with goals apart and walkable routes" =
  List.iter Level_spec.all ~f:(fun spec ->
    let geometry = build spec.index in
    let routes = Geometry.routes geometry in
    let start_center = Geometry.Rect.center (Geometry.start_box geometry) in
    let all_routes_walkable =
      Array.for_all routes ~f:(fun route ->
        polyline_is_legal geometry (start_center :: route_polyline geometry route))
    in
    let plate_centers =
      Geometry.plate_boxes geometry |> Array.map ~f:Geometry.Rect.center
    in
    let goals_legal =
      Array.for_all plate_centers ~f:(fun (x, y) ->
        Geometry.is_legal_point geometry ~x ~y)
      &&
      let x, y = Geometry.Rect.center (Geometry.exit_box geometry) in
      Geometry.is_legal_point geometry ~x ~y
    in
    let pinch_counts =
      Array.to_list routes
      |> List.map ~f:(fun route -> List.length route.pinch_boxes)
    in
    let final_count = List.length (Geometry.final_pinch_boxes geometry) in
    print_endline
      [%string
        "L%{spec.index#Int} %{spec.name}: routes walkable %{all_routes_walkable#Bool}, \
         goals legal %{goals_legal#Bool}, pinches per route \
         %{(List.map pinch_counts ~f:Int.to_string |> String.concat ~sep:\",\")}, \
         final pinches %{final_count#Int}"]);
  [%expect {|
    L1 Warm-Up: routes walkable true, goals legal true, pinches per route 0,0,0,0, final pinches 0
    L2 The Fork: routes walkable true, goals legal true, pinches per route 0,0,0,0, final pinches 0
    L3 Crosshatch: routes walkable true, goals legal true, pinches per route 0,0,0,0, final pinches 0
    L4 Switchyard: routes walkable true, goals legal true, pinches per route 0,0,0,0, final pinches 0
    L5 First Squeeze: routes walkable true, goals legal true, pinches per route 1,1,1,1, final pinches 0
    L6 The Thicket: routes walkable true, goals legal true, pinches per route 1,1,1,1, final pinches 0
    L7 The Tangle: routes walkable true, goals legal true, pinches per route 1,1,1,1, final pinches 0
    L8 The Grind: routes walkable true, goals legal true, pinches per route 1,1,1,1, final pinches 0
    L9 Hairline: routes walkable true, goals legal true, pinches per route 1,1,1,1, final pinches 0
    L10 The Needle: routes walkable true, goals legal true, pinches per route 2,2,2,2, final pinches 4
    |}]

let%expect_test "pinches actually narrow their doorway" =
  List.iter Level_spec.all ~f:(fun spec ->
    match spec.pinch with
    | None -> ()
    | Some pinch_width ->
      let geometry = build spec.index in
      let squeezes =
        Geometry.pinch_boxes geometry
        |> List.map ~f:(fun box ->
          let cx, cy = Geometry.Rect.center box in
          let center_legal = Geometry.is_legal_point geometry ~x:cx ~y:cy in
          (* Probe just past the pinch along its narrow axis: must be wall. *)
          let overshoot = (pinch_width /. 2.) +. 1.5 in
          let outside_blocked =
            match Float.( < ) box.height box.width with
            | true ->
              (not (Geometry.is_legal_point geometry ~x:cx ~y:(cy -. overshoot)))
              && not (Geometry.is_legal_point geometry ~x:cx ~y:(cy +. overshoot))
            | false ->
              (not (Geometry.is_legal_point geometry ~x:(cx -. overshoot) ~y:cy))
              && not (Geometry.is_legal_point geometry ~x:(cx +. overshoot) ~y:cy)
          in
          center_legal && outside_blocked)
      in
      print_endline
        [%string
          "L%{spec.index#Int}: %{List.length squeezes#Int} pinches, all squeezing \
           %{List.for_all squeezes ~f:Fn.id#Bool}"]);
  [%expect {|
    L5: 4 pinches, all squeezing true
    L6: 4 pinches, all squeezing true
    L7: 4 pinches, all squeezing true
    L8: 4 pinches, all squeezing true
    L9: 4 pinches, all squeezing true
    L10: 8 pinches, all squeezing true
    |}]

let%expect_test "walls are walls" =
  let geometry = build 1 in
  (* Dead center of the wall gap between two cells with no door: the
     doorway rect of a closed edge would sit exactly there. *)
  let spec = Level_spec.find_exn 1 in
  let grid =
    Grid.generate
      ~width:spec.grid_width
      ~height:spec.grid_height
      ~seed:spec.seed
      ~start:{ x = spec.grid_width / 2; y = spec.grid_height - 1 }
  in
  let closed_edge_midpoint =
    Grid.all_cells grid
    |> List.find_map ~f:(fun cell ->
      match Grid.is_in_bounds grid (Grid.Direction.step cell East) with
      | false -> None
      | true ->
        (match Grid.has_door grid cell East with
         | true -> None
         | false ->
           let x0, y0 = Geometry.cell_center geometry cell in
           let x1, _ = Geometry.cell_center geometry (Grid.Direction.step cell East) in
           Some ((x0 +. x1) /. 2., y0)))
  in
  (match closed_edge_midpoint with
   | None -> print_endline "no closed east edge found (impossible in a tree)"
   | Some (x, y) ->
     print_endline
       [%string "closed-door midpoint is wall: %{not (Geometry.is_legal_point geometry ~x ~y)#Bool}"]);
  (* Outside the maze entirely (HUD corner) is wall. *)
  print_endline
    [%string "hud corner is wall: %{not (Geometry.is_legal_point geometry ~x:5. ~y:5.)#Bool}"];
  (* The hearth is safe. *)
  let sx, sy = Geometry.Rect.center (Geometry.start_box geometry) in
  print_endline
    [%string "start box is safe: %{Geometry.is_legal_point geometry ~x:sx ~y:sy#Bool}"];
  [%expect {|
    closed-door midpoint is wall: true
    hud corner is wall: true
    start box is safe: true
    |}]
