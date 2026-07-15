open! Core

module Rect = struct
  type t =
    { x : float
    ; y : float
    ; width : float
    ; height : float
    }
  [@@deriving sexp_of]

  let contains t ~x ~y =
    Float.( >= ) x t.x
    && Float.( <= ) x (t.x +. t.width)
    && Float.( >= ) y t.y
    && Float.( <= ) y (t.y +. t.height)

  let center t = t.x +. (t.width /. 2.), t.y +. (t.height /. 2.)
end

module Goal = struct
  type t =
    | Plate of int
    | Exit
  [@@deriving sexp_of, equal]
end

(* A carved opening between two adjacent cells, normalized to the
   north-west cell of the pair so each opening has one canonical key. *)
module Edge = struct
  type t =
    { x : int
    ; y : int
    ; is_east : bool (* [true]: (x,y)-(x+1,y). [false]: (x,y)-(x,y+1). *)
    }
  [@@deriving sexp_of, compare, equal, hash]

  let between (a : Grid.Cell.t) (b : Grid.Cell.t) =
    match b.x - a.x, b.y - a.y with
    | 1, 0 -> { x = a.x; y = a.y; is_east = true }
    | -1, 0 -> { x = b.x; y = b.y; is_east = true }
    | 0, 1 -> { x = a.x; y = a.y; is_east = false }
    | 0, -1 -> { x = b.x; y = b.y; is_east = false }
    | dx, dy ->
      raise_s
        [%message "Geometry.Edge.between: cells not adjacent" (dx : int) (dy : int)]
end

module Route = struct
  type t =
    { goal : Goal.t
    ; cells : Grid.Cell.t list
    ; pinch_boxes : Rect.t list
    ; final_pinch_box : Rect.t option
    }
  [@@deriving sexp_of]
end

type t =
  { spec : Level_spec.t
  ; grid : Grid.t
  ; origin_x : float
  ; origin_y : float
  ; pitch : float
  ; east_widths : float option array array
  ; south_widths : float option array array
  ; start_box : Rect.t
  ; plate_boxes : Rect.t array
  ; exit_box : Rect.t
  ; routes : Route.t array
  ; corridor_boxes : Rect.t list
  ; pinch_boxes : Rect.t list
  ; final_pinch_boxes : Rect.t list
  }

let canvas_width = 900.
let canvas_height = 600.
let dot_radius = 4.
let min_goal_separation = 3

(* Layout: a HUD band up top, side and bottom margins around the maze, and
   the START box overhanging the maze's bottom edge (spec: "the outlined
   box, bottom center"). *)
let hud_band_height = 56.
let side_margin = 20.
let bottom_margin = 16.
let start_box_width = 64.
let start_box_max_height = 40.
let start_box_overhang = 18.
let plate_box_scale = 0.8
let exit_box_scale = 0.9
let pinch_fraction_main = 0.6
let pinch_fraction_final = 0.85

let spec t = t.spec
let start_box t = t.start_box
let plate_boxes t = t.plate_boxes
let exit_box t = t.exit_box
let routes t = t.routes
let final_pinch_boxes t = t.final_pinch_boxes
let corridor_boxes t = t.corridor_boxes
let pinch_boxes t = t.pinch_boxes

let cell_center_at ~origin_x ~origin_y ~pitch ({ x; y } : Grid.Cell.t) =
  ( origin_x +. ((Float.of_int x +. 0.5) *. pitch)
  , origin_y +. ((Float.of_int y +. 0.5) *. pitch) )

let cell_center t cell =
  cell_center_at ~origin_x:t.origin_x ~origin_y:t.origin_y ~pitch:t.pitch cell

let frame_box t =
  let grid_width = Float.of_int (Grid.width t.grid) in
  let grid_height = Float.of_int (Grid.height t.grid) in
  { Rect.x = t.origin_x
  ; y = t.origin_y
  ; width = t.pitch *. grid_width
  ; height = t.pitch *. grid_height
  }

let centered_square ~center:(cx, cy) ~side =
  { Rect.x = cx -. (side /. 2.); y = cy -. (side /. 2.); width = side; height = side }

(* The rect bridging the wall gap between the two squares an edge joins.
   Its length is [pitch - corridor] (the gap) and its breadth is the door's
   effective width — the corridor width normally, the pinch width when
   pinched. *)
let doorway_rect ~origin_x ~origin_y ~pitch ~corridor (edge : Edge.t) ~door_width =
  let cx, cy =
    cell_center_at ~origin_x ~origin_y ~pitch { Grid.Cell.x = edge.x; y = edge.y }
  in
  match edge.is_east with
  | true ->
    { Rect.x = cx +. (corridor /. 2.)
    ; y = cy -. (door_width /. 2.)
    ; width = pitch -. corridor
    ; height = door_width
    }
  | false ->
    { Rect.x = cx -. (door_width /. 2.)
    ; y = cy +. (corridor /. 2.)
    ; width = door_width
    ; height = pitch -. corridor
    }

let route_edges cells =
  let rec pairs = function
    | a :: (b :: _ as rest) -> Edge.between a b :: pairs rest
    | [ _ ] | [] -> []
  in
  pairs cells

(* The pinch for a route sits on the doorway nearest [fraction] of the way
   along the route that is neither shared with another route nor already
   pinched. Scanning prefers the deeper (later) side first, matching the
   spec's "~60% of its length". *)
let pick_pinch_edge ~edges ~edge_use_count ~taken ~fraction =
  let edge_array = Array.of_list edges in
  let count = Array.length edge_array in
  match count with
  | 0 -> None
  | _ ->
    let base =
      Int.clamp_exn
        (Int.of_float (fraction *. Float.of_int (count - 1)))
        ~min:0
        ~max:(count - 1)
    in
    let offsets =
      List.init count ~f:(fun k -> [ k; -k ])
      |> List.concat
      |> List.filter ~f:(fun offset ->
        let index = base + offset in
        index >= 0 && index < count)
    in
    List.find_map offsets ~f:(fun offset ->
      let edge = edge_array.(base + offset) in
      let is_shared =
        match Hashtbl.find edge_use_count edge with
        | Some uses -> uses >= 2
        | None -> false
      in
      match (not is_shared) && not (List.mem !taken edge ~equal:Edge.equal) with
      | true -> Some edge
      | false -> None)

let choose_goals (grid : Grid.t) =
  let open Or_error.Let_syntax in
  let grid_height = Grid.height grid in
  let grid_width = Grid.width grid in
  let start = Grid.start grid in
  let band_rows = Int.max 1 (grid_height / 6) in
  let far_enough_from chosen (cell : Grid.Cell.t) =
    List.for_all (start :: chosen) ~f:(fun other ->
      Grid.Cell.manhattan_distance cell other >= min_goal_separation)
  in
  let deepest_in ~strip ~chosen ~what =
    match
      Grid.deepest_cell grid ~among:(fun cell ->
        strip cell && far_enough_from chosen cell)
    with
    | Some cell -> Ok cell
    | None -> Or_error.error_s [%message "no valid goal cell" (what : string)]
  in
  let%bind exit_cell =
    deepest_in ~strip:(fun cell -> cell.y < band_rows) ~chosen:[] ~what:"exit"
  in
  let%bind left_plate =
    deepest_in ~strip:(fun cell -> cell.x = 0) ~chosen:[ exit_cell ] ~what:"left plate"
  in
  let%bind right_plate =
    deepest_in
      ~strip:(fun cell -> cell.x = grid_width - 1)
      ~chosen:[ exit_cell; left_plate ]
      ~what:"right plate"
  in
  let%bind bottom_plate =
    deepest_in
      ~strip:(fun cell -> cell.y = grid_height - 1)
      ~chosen:[ exit_cell; left_plate; right_plate ]
      ~what:"bottom plate"
  in
  return (exit_cell, [| left_plate; right_plate; bottom_plate |])

let build (spec : Level_spec.t) : t Or_error.t =
  let open Or_error.Let_syntax in
  let grid_width = spec.grid_width in
  let grid_height = spec.grid_height in
  let start : Grid.Cell.t = { x = grid_width / 2; y = grid_height - 1 } in
  let grid =
    Grid.generate ~width:grid_width ~height:grid_height ~seed:spec.seed ~start
  in
  let corridor = spec.corridor in
  let available_width = canvas_width -. (2. *. side_margin) in
  let available_height = canvas_height -. hud_band_height -. bottom_margin in
  let pitch =
    Float.min
      (available_width /. Float.of_int grid_width)
      (available_height /. Float.of_int grid_height)
  in
  let maze_width = pitch *. Float.of_int grid_width in
  let maze_height = pitch *. Float.of_int grid_height in
  let origin_x = (canvas_width -. maze_width) /. 2. in
  let origin_y = hud_band_height +. ((available_height -. maze_height) /. 2.) in
  let center = cell_center_at ~origin_x ~origin_y ~pitch in
  let doorway = doorway_rect ~origin_x ~origin_y ~pitch ~corridor in
  let%bind exit_cell, plate_cells = choose_goals grid in
  (* Effective door widths; pinches overwrite entries below. *)
  let east_widths =
    Array.init grid_height ~f:(fun y ->
      Array.init (grid_width - 1) ~f:(fun x ->
        Option.some_if (Grid.has_door grid { x; y } East) corridor))
  in
  let south_widths =
    Array.init (grid_height - 1) ~f:(fun y ->
      Array.init grid_width ~f:(fun x ->
        Option.some_if (Grid.has_door grid { x; y } South) corridor))
  in
  let route_cells =
    Array.append
      (Array.map plate_cells ~f:(Grid.path_from_start grid))
      [| Grid.path_from_start grid exit_cell |]
  in
  let edge_use_count = Hashtbl.create (module Edge) in
  Array.iter route_cells ~f:(fun cells ->
    List.iter (route_edges cells) ~f:(fun edge ->
      Hashtbl.incr edge_use_count edge));
  let taken = ref [] in
  let set_pinch_width (edge : Edge.t) width =
    match edge.is_east with
    | true -> east_widths.(edge.y).(edge.x) <- Some width
    | false -> south_widths.(edge.y).(edge.x) <- Some width
  in
  let%bind routes =
    Array.to_list route_cells
    |> List.mapi ~f:(fun route_index cells ->
      let goal =
        match route_index < 3 with
        | true -> Goal.Plate route_index
        | false -> Goal.Exit
      in
      let fractions =
        match spec.pinches_per_route with
        | 0 -> []
        | 1 -> [ pinch_fraction_main, false ]
        | 2 -> [ pinch_fraction_main, false; pinch_fraction_final, true ]
        | n ->
          raise_s [%message "unsupported pinches_per_route" (n : int)]
      in
      let edges = route_edges cells in
      let%bind pinches =
        List.map fractions ~f:(fun (fraction, is_final) ->
          match
            pick_pinch_edge ~edges ~edge_use_count ~taken ~fraction
          with
          | None ->
            Or_error.error_s
              [%message
                "no pinchable doorway for route"
                  (spec.index : int)
                  (route_index : int)
                  (fraction : float)]
          | Some edge ->
            taken := edge :: !taken;
            let width = Option.value_exn spec.pinch in
            set_pinch_width edge width;
            return (doorway edge ~door_width:width, is_final))
        |> Or_error.all
      in
      let pinch_boxes = List.map pinches ~f:fst in
      let final_pinch_box =
        List.find_map pinches ~f:(fun (box, is_final) ->
          Option.some_if is_final box)
      in
      return { Route.goal; cells; pinch_boxes; final_pinch_box })
    |> Or_error.all
  in
  let routes = Array.of_list routes in
  let squares =
    List.map (Grid.all_cells grid) ~f:(fun cell ->
      centered_square ~center:(center cell) ~side:corridor)
  in
  let doorways =
    List.concat_map (Grid.all_cells grid) ~f:(fun { x; y } ->
      let east =
        match x < grid_width - 1 with
        | false -> None
        | true ->
          Option.map east_widths.(y).(x) ~f:(fun width ->
            doorway { Edge.x; y; is_east = true } ~door_width:width)
      in
      let south =
        match y < grid_height - 1 with
        | false -> None
        | true ->
          Option.map south_widths.(y).(x) ~f:(fun width ->
            doorway { Edge.x; y; is_east = false } ~door_width:width)
      in
      List.filter_opt [ east; south ])
  in
  let start_center_x, _ = center start in
  let maze_bottom = origin_y +. maze_height in
  let start_box_height =
    Float.min start_box_max_height ((pitch /. 2.) +. start_box_overhang)
  in
  let start_box =
    { Rect.x = start_center_x -. (start_box_width /. 2.)
    ; y = maze_bottom +. start_box_overhang -. start_box_height
    ; width = start_box_width
    ; height = start_box_height
    }
  in
  let plate_boxes =
    Array.map plate_cells ~f:(fun cell ->
      centered_square ~center:(center cell) ~side:(corridor *. plate_box_scale))
  in
  let exit_box =
    centered_square ~center:(center exit_cell) ~side:(corridor *. exit_box_scale)
  in
  let pinch_boxes =
    Array.to_list routes |> List.concat_map ~f:(fun route -> route.Route.pinch_boxes)
  in
  let final_pinch_boxes =
    Array.to_list routes
    |> List.filter_map ~f:(fun route -> route.Route.final_pinch_box)
  in
  return
    { spec
    ; grid
    ; origin_x
    ; origin_y
    ; pitch
    ; east_widths
    ; south_widths
    ; start_box
    ; plate_boxes
    ; exit_box
    ; routes
    ; corridor_boxes = squares @ doorways
    ; pinch_boxes
    ; final_pinch_boxes
    }

let build_exn spec = Or_error.ok_exn (build spec)

let is_legal_point t ~x ~y =
  Rect.contains t.start_box ~x ~y
  ||
  let grid_width = Grid.width t.grid in
  let grid_height = Grid.height t.grid in
  let corridor = t.spec.corridor in
  let column = Int.of_float (Float.round_down ((x -. t.origin_x) /. t.pitch)) in
  let row = Int.of_float (Float.round_down ((y -. t.origin_y) /. t.pitch)) in
  match column >= 0 && column < grid_width && row >= 0 && row < grid_height with
  | false -> false
  | true ->
    let cx, cy = cell_center t { Grid.Cell.x = column; y = row } in
    let inside_square =
      Float.( <= ) (Float.abs (x -. cx)) (corridor /. 2.)
      && Float.( <= ) (Float.abs (y -. cy)) (corridor /. 2.)
    in
    inside_square
    ||
    let doorway =
      doorway_rect
        ~origin_x:t.origin_x
        ~origin_y:t.origin_y
        ~pitch:t.pitch
        ~corridor
    in
    let door_contains (edge : Edge.t) width_lookup =
      match width_lookup with
      | None -> false
      | Some door_width ->
        Rect.contains (doorway edge ~door_width) ~x ~y
    in
    let east =
      column < grid_width - 1
      && door_contains
           { Edge.x = column; y = row; is_east = true }
           t.east_widths.(row).(column)
    in
    let west =
      column > 0
      && door_contains
           { Edge.x = column - 1; y = row; is_east = true }
           t.east_widths.(row).(column - 1)
    in
    let south =
      row < grid_height - 1
      && door_contains
           { Edge.x = column; y = row; is_east = false }
           t.south_widths.(row).(column)
    in
    let north =
      row > 0
      && door_contains
           { Edge.x = column; y = row - 1; is_east = false }
           t.south_widths.(row - 1).(column)
    in
    east || west || south || north
