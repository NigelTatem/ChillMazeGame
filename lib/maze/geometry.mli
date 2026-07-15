(** Pixel-space realization of a level: every rectangle the game needs.

    Turns a {!Level_spec} into 900x600-design-unit geometry, deterministically
    (both the server and every js_of_ocaml client call {!build} and agree on
    every coordinate — this module is the "full geometry" the spec attributes
    to [levels.js]). The legal-region model follows the spec's wall test:

    {v A point is legal iff it is inside any cell square
      (corridor x corridor, cell-centered), any doorway rect (pinch
      doorways use their own width), the START box, a plate, or the exit. v}

    Plates and the exit sit inside cell squares, so {!is_legal_point} only
    needs squares, doorways and the START box. Everything else here (routes,
    pinch boxes, centers) exists for the engine's goal checks and the
    client's rendering.

    Goal placement (spec section 05): the exit is the BFS-deepest cell in
    the top band; plates are the deepest cells hugging the left, right and
    bottom edges; all goals sit at least {!min_goal_separation} cells from
    each other and from START. Pinches narrow one doorway per route at ~60%
    of the route's length (plus one at ~85% on level 10 — the "final pinch"
    classic mode weaponizes), never on a segment shared between routes.
    {!build} returns [Error] when a seed cannot satisfy those rules;
    [tools/seed_search.exe] only bakes seeds for which it succeeds. *)

open! Core

module Rect : sig
  type t =
    { x : float
    ; y : float
    ; width : float
    ; height : float
    }
  [@@deriving sexp_of]

  val contains : t -> x:float -> y:float -> bool
  val center : t -> float * float
end

module Goal : sig
  (** [Plate 0] hugs the left edge, [Plate 1] the right, [Plate 2] the
      bottom; [Exit] lives in the top band. Plate indices match
      [Protocol.Room_info.plate_owners]. *)
  type t =
    | Plate of int
    | Exit
  [@@deriving sexp_of, equal]
end

module Route : sig
  type t =
    { goal : Goal.t
    ; cells : Grid.Cell.t list (** Unique tree path, START cell first. *)
    ; pinch_boxes : Rect.t list
    ; final_pinch_box : Rect.t option
          (** Only on levels with two pinches per route (level 10): the ~85%
              pinch, the classic-mode trigger zone. *)
    }
  [@@deriving sexp_of]
end

type t

(** Canvas design size; all coordinates live in this space and every client
    scales it to its own viewport (spec section 04). *)
val canvas_width : float

val canvas_height : float

(** Visual radius of a pal's dot. Collision treats the cursor as a point;
    the engine's bump rule uses [2 * dot_radius]. *)
val dot_radius : float

val min_goal_separation : int

val build : Level_spec.t -> t Or_error.t

(** For baked {!Level_spec} seeds, which are searched under the constraint
    that {!build} succeeds. *)
val build_exn : Level_spec.t -> t

val spec : t -> Level_spec.t
val is_legal_point : t -> x:float -> y:float -> bool
val start_box : t -> Rect.t

(** Index order: left, right, bottom — see {!Goal}. Touching your own plate
    box arms it. *)
val plate_boxes : t -> Rect.t array

val exit_box : t -> Rect.t

(** Order: plates 0..2, then the runner's exit route. *)
val routes : t -> Route.t array

(** Union of the classic-mode trigger zones of all routes; empty except on
    two-pinch levels. *)
val final_pinch_boxes : t -> Rect.t list

(** Every legal rect except the START box — cell squares plus doorways at
    their effective widths. The client paints these as corridor; because the
    same rects back {!is_legal_point}, what you see is exactly where you may
    walk. *)
val corridor_boxes : t -> Rect.t list

(** All pinched doorways, for the bright-highlight rendering. *)
val pinch_boxes : t -> Rect.t list

val cell_center : t -> Grid.Cell.t -> float * float
val frame_box : t -> Rect.t
