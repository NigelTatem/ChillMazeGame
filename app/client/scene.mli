(** Draws one frame of the game canvas in the atlas-card style of the
    design spec: warm paper, dark-cocoa walls, pals' route stripes, gold
    pinch highlights, the outlined START hearth, color-matched plates with
    little faces, and the warm exit box.

    Rendering is two-layer: everything static per level (walls, corridors,
    stripes, pinches, START, footer stats) is painted once into an
    offscreen canvas keyed on level/scale/roles and blitted each frame;
    only plates, the exit, cursors and the HUD are redrawn live. Level 10
    repaints ~1700 rects — cached, that cost is paid once per level, not
    per frame. *)

open! Core
module Geometry := Knot_maze.Geometry
module Protocol := Knot_protocol.Protocol

type t

val create : Canvas_graphics.t -> t

module Frame : sig
  type t =
    { geometry : Geometry.t
    ; room : Protocol.Room_info.t option
    ; my_slot : int
    ; armed : bool array
    ; exit_unlocked : bool
    ; pals : Protocol.Pal_position.t list (** Everyone but me (I draw from the live mouse). *)
    ; mouse : float * float
    ; my_live : bool
    ; elapsed_seconds : float
    ; show_stripes : bool
    ; scale : float
    ; dpr : float
    }
end

val draw : t -> Frame.t -> unit
