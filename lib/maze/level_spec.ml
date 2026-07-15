open! Core

type t =
  { index : int
  ; name : string
  ; par_seconds : int
  ; grid_width : int
  ; grid_height : int
  ; corridor : float
  ; pinch : float option
  ; pinches_per_route : int
  ; dead_ends : int
  ; seed : int
  }
[@@deriving sexp_of]

(* Seeds baked by [tools/seed_search.exe]; see the mli. Re-run [make seeds]
   if generation order in {!Grid} ever changes. *)
let all =
  [ { index = 1
    ; name = "Warm-Up"
    ; par_seconds = 15
    ; grid_width = 9
    ; grid_height = 6
    ; corridor = 63.
    ; pinch = None
    ; pinches_per_route = 0
    ; dead_ends = 7
    ; seed = 2
    }
  ; { index = 2
    ; name = "The Fork"
    ; par_seconds = 20
    ; grid_width = 11
    ; grid_height = 7
    ; corridor = 49.
    ; pinch = None
    ; pinches_per_route = 0
    ; dead_ends = 12
    ; seed = 15
    }
  ; { index = 3
    ; name = "Crosshatch"
    ; par_seconds = 30
    ; grid_width = 13
    ; grid_height = 8
    ; corridor = 40.
    ; pinch = None
    ; pinches_per_route = 0
    ; dead_ends = 15
    ; seed = 95
    }
  ; { index = 4
    ; name = "Switchyard"
    ; par_seconds = 40
    ; grid_width = 15
    ; grid_height = 10
    ; corridor = 32.
    ; pinch = None
    ; pinches_per_route = 0
    ; dead_ends = 15
    ; seed = 39
    }
  ; { index = 5
    ; name = "First Squeeze"
    ; par_seconds = 55
    ; grid_width = 18
    ; grid_height = 12
    ; corridor = 26.
    ; pinch = Some 13.
    ; pinches_per_route = 1
    ; dead_ends = 22
    ; seed = 3
    }
  ; { index = 6
    ; name = "The Thicket"
    ; par_seconds = 70
    ; grid_width = 21
    ; grid_height = 14
    ; corridor = 21.
    ; pinch = Some 11.
    ; pinches_per_route = 1
    ; dead_ends = 29
    ; seed = 3
    }
  ; { index = 7
    ; name = "The Tangle"
    ; par_seconds = 85
    ; grid_width = 24
    ; grid_height = 16
    ; corridor = 18.
    ; pinch = Some 9.
    ; pinches_per_route = 1
    ; dead_ends = 48
    ; seed = 173
    }
  ; { index = 8
    ; name = "The Grind"
    ; par_seconds = 100
    ; grid_width = 28
    ; grid_height = 18
    ; corridor = 15.
    ; pinch = Some 8.
    ; pinches_per_route = 1
    ; dead_ends = 55
    ; seed = 27
    }
  ; { index = 9
    ; name = "Hairline"
    ; par_seconds = 120
    ; grid_width = 32
    ; grid_height = 21
    ; corridor = 12.
    ; pinch = Some 7.
    ; pinches_per_route = 1
    ; dead_ends = 76
    ; seed = 1
    }
  ; { index = 10
    ; name = "The Needle"
    ; par_seconds = 150
    ; grid_width = 36
    ; grid_height = 24
    ; corridor = 10.
    ; pinch = Some 5.
    ; pinches_per_route = 2
    ; dead_ends = 92
    ; seed = 6
    }
  ]

let max_level = List.length all

let find_exn index =
  match List.find all ~f:(fun t -> t.index = index) with
  | Some t -> t
  | None -> raise_s [%message "Level_spec.find_exn: no such level" (index : int)]
