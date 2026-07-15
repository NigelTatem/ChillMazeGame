open! Core

module Timing = struct
  let tick_hz = 30.
  let prank_seconds = 5.0
  let restart_delay_seconds = 5.6
  let clear_pause_seconds = 1.8
end

module Pals = struct
  let names = [| "You"; "Pip"; "Kai"; "Mo" |]
  let count = Array.length names

  let canonical_name ~slot =
    match slot >= 0 && slot < count with
    | true -> names.(slot)
    | false -> raise_s [%message "Pals.canonical_name: no such slot" (slot : int)]
end

module Cause = struct
  type t =
    | Wall_kiss
    | Teleport_jump
    | Window_left
    | Bumped of { other_slot : int }
    | Classic_pinch
  [@@deriving sexp, equal]
end

module Player_info = struct
  type t =
    { slot : int
    ; name : string
    ; has_clip : bool
    ; clip_version : int
    }
  [@@deriving sexp]
end

module Room_info = struct
  type t =
    { players : Player_info.t list
    ; host : int option
    ; classic_enabled : bool
    ; start_level : int
    ; expected_pals : int
    ; runner : int option
    ; plate_owners : int option list
    ; note : string option
    }
  [@@deriving sexp]
end

module Pal_position = struct
  type t =
    { slot : int
    ; x : float
    ; y : float
    ; is_live : bool
    }
  [@@deriving sexp]
end

let wire_of_sexp_conv t_of_sexp wire =
  Or_error.try_with (fun () -> t_of_sexp (Sexp.of_string wire))

module Client_to_server = struct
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

  let to_wire t = Sexp.to_string_mach (sexp_of_t t)
  let of_wire wire = wire_of_sexp_conv t_of_sexp wire
end

module Server_to_client = struct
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

  let to_wire t = Sexp.to_string_mach (sexp_of_t t)
  let of_wire wire = wire_of_sexp_conv t_of_sexp wire
end
