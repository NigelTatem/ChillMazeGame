(** OCaml [Graphics]-shaped drawing on an HTML canvas.

    The design spec resolves the "build this with OCaml Graphics" wish
    against the browser's reality: "stdlib Graphics is native-window only —
    it cannot run in a browser. Keep OCaml + web multiplayer via
    js_of_ocaml for the client (canvas mirrors the Graphics API)". This
    module is that mirror: the classic verbs — {!set_color}, {!fill_rect},
    {!fill_circle}, {!moveto}/{!lineto}, {!draw_string} — implemented on a
    2D canvas context.

    One deliberate deviation: the origin is the TOP-left and [y] grows
    downward, matching both the canvas and the 900x600 design-unit space
    that {!Knot_maze.Geometry} and the wire protocol use. Mirroring
    [Graphics]' bottom-left origin would have put a silent flip between
    the collision engine and every draw call.

    Coordinates are design units; {!begin_frame} applies the
    scale-to-viewport and device-pixel-ratio transform (spec: "each client
    scales to its own viewport"). *)

open! Core
open Js_of_ocaml

type t

(** Wrap an existing canvas element (see {!Browser.canvas_exn}). *)
val attach : Dom_html.canvasElement Js.t -> t

val canvas : t -> Dom_html.canvasElement Js.t

(** Size backing store to [design px * scale * dpr], set the CSS size, and
    reset the transform so subsequent calls draw in design units. *)
val begin_frame : t -> width:float -> height:float -> scale:float -> dpr:float -> unit

(** Graphics mirror. *)

val rgb : int -> int -> int -> int
val set_color : t -> int -> unit
val set_alpha : t -> float -> unit
val fill_rect : t -> x:float -> y:float -> width:float -> height:float -> unit
val draw_rect : t -> x:float -> y:float -> width:float -> height:float -> line_width:float -> unit
val fill_circle : t -> x:float -> y:float -> radius:float -> unit
val draw_circle : t -> x:float -> y:float -> radius:float -> line_width:float -> unit
val moveto : t -> x:float -> y:float -> unit
val lineto : t -> x:float -> y:float -> line_width:float -> unit

(** Draws at the current point like [Graphics.draw_string]; see {!text} for
    the placed variant the HUD uses. *)
val draw_string : t -> string -> size:float -> unit

(** Beyond-[Graphics] conveniences. *)

val fill_round_rect
  :  t
  -> x:float
  -> y:float
  -> width:float
  -> height:float
  -> radius:float
  -> unit

val draw_round_rect
  :  t
  -> x:float
  -> y:float
  -> width:float
  -> height:float
  -> radius:float
  -> line_width:float
  -> unit

val polyline : t -> (float * float) list -> line_width:float -> unit

val text
  :  t
  -> string
  -> x:float
  -> y:float
  -> size:float
  -> ?weight:string
  -> ?align:string (** canvas textAlign: "left" | "center" | "right" *)
  -> ?mono:bool
  -> unit
  -> unit

(** Blit another canvas at the origin, scaled to [width * height] design
    units — used for the cached static maze layer, whose backing store is
    DPR-scaled. *)
val blit : t -> Dom_html.canvasElement Js.t -> width:float -> height:float -> unit
