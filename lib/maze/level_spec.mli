(** The level atlas: ten seeded labyrinths, "Warm-Up" through "The Needle".

    Transcribed from section 03 of the design spec (Knot Alone, V4). The
    grid tightens from 9x6 to 36x24 while corridors narrow from 63 px to
    10 px; from level 5 every route carries a pinch, and level 10 carries
    two per route (the second is the "final pinch" that classic mode turns
    into the homage trap).

    [seed] values are baked by [tools/seed_search.exe]: for each level it is
    the first seed whose maze reproduces the atlas dead-end count {i and}
    admits a valid goal/pinch placement in {!Geometry.build}. The original
    [levels.js] referenced by the spec was not available, so seeds differ
    from the atlas screenshots, but every printed constraint (grid,
    corridor, pinch width, dead ends, par) is honored. *)

type t =
  { index : int (** 1-based level number. *)
  ; name : string
  ; par_seconds : int
  ; grid_width : int
  ; grid_height : int
  ; corridor : float (** Corridor width in 900x600 design px. *)
  ; pinch : float option (** Pinched-doorway width, when the level has pinches. *)
  ; pinches_per_route : int (** 0 for levels 1-4, 1 for 5-9, 2 for level 10. *)
  ; dead_ends : int (** Atlas dead-end count the seed must reproduce. *)
  ; seed : int
  }
[@@deriving sexp_of]

val all : t list

(** [find_exn index] raises if [index] is outside [1 .. 10]. *)
val find_exn : int -> t

val max_level : int
