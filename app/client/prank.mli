(** The payoff: a fullscreen, unmuted, unskippable overlay for
    {!Protocol.Timing.prank_seconds} whenever anyone fails.

    Plays the failing pal's uploaded clip when they have one; otherwise the
    built-in "dancing friend" placeholder — a canvas stick figure with a
    loud square-wave tune from {!Audio}. The overlay ignores all input;
    the server restarts the level shortly after it ends.

    Autoplay: browsers only allow unmuted [play()] on elements with a user
    gesture in their history, so {!bless} must run inside the first click
    (it plays the video muted for an instant). If unmuted playback is still
    refused at show time, the clip falls back to the dance rather than
    playing silently. *)

open! Core

type t

val create : audio:Audio.t -> t

(** Call from a user-gesture handler, once. *)
val bless : t -> unit

val is_active : t -> bool

val show
  :  t
  -> clip_url:string option
  -> caption:string
  -> on_done:(unit -> unit)
  -> unit
