(** A perfect maze: a spanning tree carved over a [width * height] cell grid.

    Carved with the recursive-backtracker algorithm driven by {!Rng}, so a
    given [(width, height, seed, start)] tuple yields the identical maze in
    every runtime — the Dream server and the js_of_ocaml client both call
    {!generate} and agree on every wall. Because the maze is a tree, the
    route between any two cells is unique; {!Geometry} leans on this to draw
    each pal's route stripe and to place pinches.

    Coordinates follow the canvas convention: row [0] is the top edge and
    [y] grows downward. *)

module Cell : sig
  type t =
    { x : int (** Column, [0 .. width - 1]; [0] is the left edge. *)
    ; y : int (** Row, [0 .. height - 1]; [0] is the top edge. *)
    }
  [@@deriving sexp_of, compare, equal, hash]

  val manhattan_distance : t -> t -> int
end

module Direction : sig
  type t =
    | North
    | East
    | South
    | West
  [@@deriving sexp_of, equal, enumerate]

  (** [step cell t] is the neighboring cell in direction [t]. The result may
      be out of bounds; check with {!val:is_in_bounds}. *)
  val step : Cell.t -> t -> Cell.t
end

type t

(** [generate ~width ~height ~seed ~start] carves the maze. Raises on
    degenerate dimensions ([< 2]) or an out-of-bounds [start]. Determinism
    contract: neighbor candidates are considered in {!Direction.all} order
    and chosen with {!Rng.next_int}, so never reorder those without
    re-baking every seed in {!Level_spec}. *)
val generate : width:int -> height:int -> seed:int -> start:Cell.t -> t

val width : t -> int
val height : t -> int
val start : t -> Cell.t
val is_in_bounds : t -> Cell.t -> bool

(** [has_door t cell direction] is [true] when the wall between [cell] and
    its neighbor has been carved open. Out-of-bounds queries are [false]. *)
val has_door : t -> Cell.t -> Direction.t -> bool

(** BFS distance from [start] along open doors. In a tree this is also the
    length of the unique path. *)
val depth : t -> Cell.t -> int

(** The unique tree path, [start] first, [cell] last. *)
val path_from_start : t -> Cell.t -> Cell.t list

(** Cells with exactly one door, excluding [start]. The atlas in the design
    spec pins this count per level; {!Level_spec} seeds are baked to match. *)
val dead_end_count : t -> int

(** Deepest cell satisfying [among]; [None] if no cell does. Ties break
    toward the first cell in row-major order, keeping selection
    deterministic. *)
val deepest_cell : t -> among:(Cell.t -> bool) -> Cell.t option

val all_cells : t -> Cell.t list
