(** One room's authoritative game state — every rule, no IO.

    The Dream server owns the sockets and the clock; this module owns the
    truth (spec: "server-authoritative: server owns collision, plate
    arming, win/fail"). Mutations return {!Event.t} lists for the server to
    broadcast; time-driven transitions ({!prank_finished},
    {!clear_pause_finished}) are separate entry points the server calls
    from its timers, keeping this module deterministic and directly
    testable — [lib/engine/test] plays entire levels through
    {!handle_position}.

    House rules enforced here:
    - a pal is a ghost until their cursor touches the START box; ghosts
      never fail, arm, or bump ("everyone spawns at START");
    - any live pal whose cursor segment leaves the legal region fails the
      whole team ({!Protocol.Cause.Wall_kiss}) — segments are sampled every
      {!collision_sample_spacing} px so walls can't be skipped through;
    - a cursor step longer than {!max_step_px} is
      {!Protocol.Cause.Teleport_jump} ("no teleport cheating"), and leaving
      the window is {!Protocol.Cause.Window_left};
    - two live pals within {!bump_distance} px collide
      ({!Protocol.Cause.Bumped}) unless either is inside the START box —
      the hearth is a safe zone, so spawning together is fine;
    - roles come from join order: last joiner is the Runner; earlier
      joiners take plates left/right/bottom in order; leftover plates
      auto-arm at level start (solo play is classic scary-maze);
    - with classic mode on, entering any final-pinch doorway of level 10
      fires {!Protocol.Cause.Classic_pinch} regardless of input — the
      homage to the original — and the room lands on {!phase} [Gotcha]. *)

open! Core
module Geometry := Knot_maze.Geometry
module Protocol := Knot_protocol.Protocol

module Event : sig
  (** What the server must tell the clients (and, for [Failed] /
      [Level_cleared], which timer to start). Ordering within a returned
      list is broadcast order. *)
  type t =
    | Room_changed of { note : string option }
    | Level_started of { level : int }
    | Plate_armed of
        { index : int
        ; by : int
        }
    | Exit_unlocked
    | Failed of
        { by : int
        ; cause : Protocol.Cause.t
        }
    | Level_cleared of { level : int }
    | Game_won of { fail_count : int }
  [@@deriving sexp_of]
end

module Phase : sig
  type t =
    | Lobby
    | Playing of { level : int }
    | Prank_pause of
        { level : int
        ; by : int
        }
    | Clear_pause of { level : int }
    | Won
    | Gotcha of { by : int }
  [@@deriving sexp_of]
end

type t [@@deriving sexp_of]

(** Spec: "cursor jumps > 40 design-px in one tick … count as a wall kiss". *)
val max_step_px : float

(** Two dots of radius {!Geometry.dot_radius} touching. *)
val bump_distance : float

val collision_sample_spacing : float
val create : code:string -> t
val code : t -> string
val phase : t -> Phase.t
val is_playing : t -> bool
val geometry : t -> Geometry.t option

(** Lowest occupied slot hosts; the badge migrates if the host leaves. *)
val host : t -> int option

(** [join t ~name] seats the pal in the lowest free slot. Errors when the
    room is full or a game is running. An all-whitespace [name] falls back
    to the slot's {!Protocol.Pals.canonical_name}. *)
val join : t -> name:string -> (int * Event.t list) Or_error.t

(** Idempotent; a departure mid-game aborts the run back to the lobby. *)
val leave : t -> slot:int -> Event.t list

val clip_uploaded : t -> slot:int -> Event.t list

(** Host-only lobby controls. The [set_*] trio is additionally lobby-only,
    which keeps the invariant that a {!Protocol.Server_to_client.Room_state}
    broadcast always means "the room is in the lobby" — clients rely on it
    to decide when to leave the game screen. *)
val start : t -> by:int -> Event.t list Or_error.t

val set_classic : t -> by:int -> enabled:bool -> Event.t list Or_error.t
val set_start_level : t -> by:int -> level:int -> Event.t list Or_error.t

(** Errors if [count] is below the number already seated. *)
val set_expected_pals : t -> by:int -> count:int -> Event.t list Or_error.t

(** The 30 Hz entry point. Position updates are accepted in any phase (they
    keep ghost cursors moving) but rules only run while {!Phase.Playing}. *)
val handle_position : t -> slot:int -> x:float -> y:float -> Event.t list

val handle_window_left : t -> slot:int -> Event.t list

(** Server timer callbacks: restart the level after a prank
    ({!Protocol.Timing.restart_delay_seconds}) / advance past a clear
    ({!Protocol.Timing.clear_pause_seconds}). No-ops in other phases, so a
    stale timer can never corrupt state. *)
val prank_finished : t -> Event.t list

val clear_pause_finished : t -> Event.t list

(** Host-only; from any non-lobby phase (victory screen, gotcha screen, or
    a mid-game bail). *)
val return_to_lobby : t -> by:int -> Event.t list Or_error.t

(** Lobby snapshot for broadcast. [note] becomes a transient client toast. *)
val room_info : t -> note:string option -> Protocol.Room_info.t

(** [None] outside {!Phase.Playing} — there is nothing to stream. *)
val tick : t -> Protocol.Server_to_client.t option
