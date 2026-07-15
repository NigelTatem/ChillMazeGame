(** The cozy palette, matching the design spec's atlas cards: warm paper,
    dark-cocoa walls, and one color per pal (orange You, green Pip, pink
    Kai, blue Mo). Colors are [0xRRGGBB] ints as {!Canvas_graphics.rgb}
    produces, so they flow straight into [set_color]. *)

val paper : int
val panel : int
val ink : int
val corridor : int
val red : int
val warm_red : int
val gold : int
val white : int
val muted : int

(** [pal_color ~slot] raises outside [0 .. 3] — slots come from the server,
    which never mints others. *)
val pal_color : slot:int -> int

(** Mix [color] toward white; [amount] in [0, 1]. For armed-plate glow. *)
val lighten : int -> amount:float -> int
