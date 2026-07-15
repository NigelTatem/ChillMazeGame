open! Core

module Cell = struct
  type t =
    { x : int
    ; y : int
    }
  [@@deriving sexp_of, compare, equal, hash]

  let manhattan_distance a b = abs (a.x - b.x) + abs (a.y - b.y)
end

module Direction = struct
  type t =
    | North
    | East
    | South
    | West
  [@@deriving sexp_of, equal, enumerate]

  let step ({ x; y } : Cell.t) t : Cell.t =
    match t with
    | North -> { x; y = y - 1 }
    | East -> { x = x + 1; y }
    | South -> { x; y = y + 1 }
    | West -> { x = x - 1; y }
end

type t =
  { width : int
  ; height : int
  ; start : Cell.t
  ; open_east : bool array array (* [.(y).(x)]: door (x,y)-(x+1,y) *)
  ; open_south : bool array array (* [.(y).(x)]: door (x,y)-(x,y+1) *)
  ; depth : int array array
  ; parent : Cell.t option array array
  }

let width t = t.width
let height t = t.height
let start t = t.start

let is_in_bounds t ({ x; y } : Cell.t) =
  x >= 0 && x < t.width && y >= 0 && y < t.height

let has_door t ({ x; y } as cell : Cell.t) (direction : Direction.t) =
  is_in_bounds t cell
  &&
  match direction with
  | East -> x < t.width - 1 && t.open_east.(y).(x)
  | West -> x > 0 && t.open_east.(y).(x - 1)
  | South -> y < t.height - 1 && t.open_south.(y).(x)
  | North -> y > 0 && t.open_south.(y - 1).(x)

let open_door t (cell : Cell.t) (direction : Direction.t) =
  match direction with
  | East -> t.open_east.(cell.y).(cell.x) <- true
  | West -> t.open_east.(cell.y).(cell.x - 1) <- true
  | South -> t.open_south.(cell.y).(cell.x) <- true
  | North -> t.open_south.(cell.y - 1).(cell.x) <- true

let all_cells t =
  List.init t.height ~f:(fun y -> List.init t.width ~f:(fun x -> { Cell.x; y }))
  |> List.concat

let carve t ~seed =
  let rng = Rng.create ~seed in
  let visited = Array.make_matrix ~dimx:t.height ~dimy:t.width false in
  visited.(t.start.y).(t.start.x) <- true;
  let stack = ref [ t.start ] in
  let unvisited_neighbors cell =
    List.filter_map Direction.all ~f:(fun direction ->
      let next = Direction.step cell direction in
      match is_in_bounds t next && not visited.(next.y).(next.x) with
      | true -> Some (direction, next)
      | false -> None)
  in
  while not (List.is_empty !stack) do
    let cell = List.hd_exn !stack in
    match unvisited_neighbors cell with
    | [] -> stack := List.tl_exn !stack
    | choices ->
      let direction, next =
        List.nth_exn choices (Rng.next_int rng ~bound:(List.length choices))
      in
      open_door t cell direction;
      visited.(next.y).(next.x) <- true;
      stack := next :: !stack
  done

let measure_depths t =
  let queue = Queue.create () in
  t.depth.(t.start.y).(t.start.x) <- 0;
  Queue.enqueue queue t.start;
  while not (Queue.is_empty queue) do
    let cell = Queue.dequeue_exn queue in
    List.iter Direction.all ~f:(fun direction ->
      match has_door t cell direction with
      | false -> ()
      | true ->
        let next = Direction.step cell direction in
        (match t.depth.(next.y).(next.x) with
         | -1 ->
           t.depth.(next.y).(next.x) <- t.depth.(cell.y).(cell.x) + 1;
           t.parent.(next.y).(next.x) <- Some cell;
           Queue.enqueue queue next
         | _ -> ()))
  done

let generate ~width ~height ~seed ~start:(start_cell : Cell.t) =
  if width < 2 || height < 2
  then
    raise_s
      [%message "Grid.generate: dimensions must be >= 2" (width : int) (height : int)];
  let t =
    { width
    ; height
    ; start = start_cell
    ; open_east = Array.make_matrix ~dimx:height ~dimy:(width - 1) false
    ; open_south = Array.make_matrix ~dimx:(height - 1) ~dimy:width false
    ; depth = Array.make_matrix ~dimx:height ~dimy:width (-1)
    ; parent = Array.make_matrix ~dimx:height ~dimy:width None
    }
  in
  if not (is_in_bounds t start_cell)
  then raise_s [%message "Grid.generate: start out of bounds" (start_cell : Cell.t)];
  carve t ~seed;
  measure_depths t;
  t

let depth t (cell : Cell.t) = t.depth.(cell.y).(cell.x)

let path_from_start t (cell : Cell.t) =
  let rec collect acc (cell : Cell.t) =
    match t.parent.(cell.y).(cell.x) with
    | None -> cell :: acc
    | Some parent -> collect (cell :: acc) parent
  in
  collect [] cell

let door_count t cell = List.count Direction.all ~f:(has_door t cell)

let dead_end_count t =
  List.count (all_cells t) ~f:(fun cell ->
    door_count t cell = 1 && not (Cell.equal cell t.start))

let deepest_cell t ~among =
  List.fold (all_cells t) ~init:None ~f:(fun best cell ->
    match among cell with
    | false -> best
    | true ->
      (match best with
       | None -> Some cell
       | Some current -> (match depth t cell > depth t current with
         | true -> Some cell
         | false -> best)))
