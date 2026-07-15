(** Cozy WebAudio: soft chimes for game beats and the loud, goofy fallback
    tune behind {!Prank}'s built-in dance animation.

    Browsers gate audio behind a user gesture; {!unlock} must be called
    from a click/pointer handler before anything will sound (see
    {!App}'s first-gesture hook). All sounds are synthesized — no audio
    assets to ship. *)

type t

val create : unit -> t

(** Create/resume the AudioContext. Safe to call repeatedly. *)
val unlock : t -> unit

val set_enabled : t -> bool -> unit
val is_enabled : t -> bool

val chime_plate : t -> unit
val chime_unlock : t -> unit
val chime_clear : t -> unit
val chime_won : t -> unit

(** The "dancing friend" placeholder track: a bouncy square-wave loop, loud
    on purpose (the prank is the point). Runs until {!dance_stop}. *)
val dance_start : t -> unit

val dance_stop : t -> unit
