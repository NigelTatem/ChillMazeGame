(** Wire messages between the Dream server and js_of_ocaml clients.

    Both ends are OCaml, so the wire format is machine sexps of these types
    — no hand-written codec to drift. Messages ride the [/ws] websocket;
    prank-clip bytes ride plain HTTP ([POST]/[GET /clip/<room>/<slot>]),
    versioned by {!Player_info.clip_version} so clients can re-preload after
    a re-upload.

    The server is authoritative (spec section 04): clients stream
    {!Client_to_server.Position} at 30 Hz and the server owns collision,
    plate arming and win/fail, which arrive back as {!Server_to_client}
    events. Positions are in the 900x600 design-unit space of
    [Knot_maze.Geometry].

    Untrusted input crosses this boundary, so {!Client_to_server.of_string}
    returns [Or_error.t] rather than trusting the peer. *)

open! Core

module Timing : sig
  (** Rhythm constants shared by server, client and tests. The prank clip is
      "unmuted, unskippable (~5 s)": clients hold the overlay for
      {!prank_seconds}; the server restarts the level at
      {!restart_delay_seconds} so the new level lands just after every
      overlay has finished. *)

  val tick_hz : float (** Cursor stream and state broadcast rate (spec: 30 Hz). *)

  val prank_seconds : float
  val restart_delay_seconds : float
  val clear_pause_seconds : float (** "level clear" beat before the next level begins. *)
end

module Pals : sig
  (** The four canonical pals, in slot order: You, Pip, Kai, Mo. *)

  val count : int

  (** [canonical_name ~slot] raises on slots outside [0 .. count - 1]. *)
  val canonical_name : slot:int -> string
end

module Cause : sig
  (** Why a run ended. Every cause except {!Classic_pinch} restarts the
      level after the prank clip; [Classic_pinch] is the level-10 homage
      trap — the game ends on the gotcha screen instead. *)
  type t =
    | Wall_kiss
    | Teleport_jump (** Cursor moved more than the per-tick limit: no teleport cheating. *)
    | Window_left
    | Bumped of { other_slot : int } (** Two live pals collided in a corridor. *)
    | Classic_pinch
  [@@deriving sexp, equal]
end

module Player_info : sig
  type t =
    { slot : int (** 0..3; fixes the pal's color and default name. *)
    ; name : string
    ; has_clip : bool
    ; clip_version : int (** Bumped on every upload; cache-busts preloads. *)
    }
  [@@deriving sexp]
end

module Room_info : sig
  (** Lobby snapshot, rebroadcast whenever it changes. [runner] and
      [plate_owners] are computed by the engine from join order (last
      joiner runs; plates go round-robin; unowned plates auto-arm), so
      clients never re-derive roles. *)
  type t =
    { players : Player_info.t list
    ; host : int option
    ; classic_enabled : bool
    ; start_level : int
    ; expected_pals : int
    ; runner : int option
    ; plate_owners : int option list (** Index order: left, right, bottom plate. *)
    ; note : string option (** Transient toast, e.g. "Pip left the maze". *)
    }
  [@@deriving sexp]
end

module Pal_position : sig
  type t =
    { slot : int
    ; x : float
    ; y : float
    ; is_live : bool
          (** [false] until the pal touches the START box; ghosts don't
              collide, arm plates, or bump. *)
    }
  [@@deriving sexp]
end

module Client_to_server : sig
  type t =
    | Create_room of { name : string }
    | Join_room of
        { code : string
        ; name : string
        }
    | Start_game
    | Set_classic of { enabled : bool }
    | Set_start_level of { level : int }
    | Set_expected_pals of { count : int }
    | Position of
        { x : float
        ; y : float
        }
    | Window_left
    | Return_to_lobby
  [@@deriving sexp]

  val to_wire : t -> string
  val of_wire : string -> t Or_error.t
end

module Server_to_client : sig
  type t =
    | Joined of
        { code : string
        ; you : int
        }
    | Room_state of Room_info.t
    | Level_started of { level : int }
    | Tick of
        { pals : Pal_position.t list
        ; armed : bool list
        }
    | Plate_armed of
        { index : int
        ; by : int
        }
    | Exit_unlocked
    | Failed of
        { by : int
        ; cause : Cause.t
        }
    | Level_cleared of { level : int }
    | Game_won of { fail_count : int }
    | Error_message of { message : string }
  [@@deriving sexp]

  val to_wire : t -> string
  val of_wire : string -> t Or_error.t
end
