(** The client's only doorway to the browser: DOM, websocket, XHR, storage.

    Every other client module ({!Canvas_graphics}, {!Audio}, {!Prank},
    {!App}) speaks plain OCaml through this API. Typed js_of_ocaml bindings
    are used where the API surface has been stable for a decade (documents,
    canvas contexts); [Js.Unsafe] is confined to the fringes that the typed
    bindings model poorly or not at all (event coordinate floats, media
    element promises, WebAudio-adjacent globals, clipboard, history). *)

open! Core
open Js_of_ocaml

module El : sig
  type t = Dom_html.element Js.t
end

(** Raises when the element is missing — the ids are baked into
    [static/index.html], so absence is a build defect, not user input. *)
val by_id_exn : string -> El.t

(** For elements that legitimately come and go (re-rendered lobby cards,
    self-removing toasts). *)
val by_id_opt : string -> El.t option

val canvas_exn : string -> Dom_html.canvasElement Js.t
val ctx_2d : Dom_html.canvasElement Js.t -> Dom_html.canvasRenderingContext2D Js.t
val create_canvas : unit -> Dom_html.canvasElement Js.t
val set_html : El.t -> string -> unit

(** [insertAdjacentHTML "beforeend"] — appends without re-rendering (and
    re-animating) existing children; toasts stack this way. *)
val append_html : El.t -> string -> unit

val set_text : El.t -> string -> unit
val add_class : El.t -> string -> unit
val remove_class : El.t -> string -> unit
val toggle_class : El.t -> string -> unit

(** Remove the element from its parent. *)
val remove_element : El.t -> unit

(** [document.execCommand "copy"] on the current selection; pair with
    {!select_input_text}. Deprecated API but universally supported, and it
    works on plain http where [navigator.clipboard] does not. *)
val exec_copy : unit -> unit

(** Which top-level screen is visible; CSS keys off
    [body\[data-screen\]]. *)
val set_screen : string -> unit

val set_disabled : El.t -> bool -> unit
val input_value : El.t -> string
val set_input_value : El.t -> string -> unit
val is_checked : El.t -> bool
val set_checked : El.t -> bool -> unit
val on_click : El.t -> (unit -> unit) -> unit
val on_change : El.t -> (unit -> unit) -> unit

(** [listen_window]/[listen_document] attach via [addEventListener]; the
    callback receives the raw event object for {!event_client_xy}. *)
val listen_window : string -> (Js.Unsafe.any -> unit) -> unit

val listen_document : string -> (Js.Unsafe.any -> unit) -> unit
val listen : El.t -> string -> (Js.Unsafe.any -> unit) -> unit
val event_client_xy : Js.Unsafe.any -> float * float

(** [left, top, width, height] in CSS pixels. *)
val bounding_rect : El.t -> float * float * float * float

val now_ms : unit -> float

(** Self-rescheduling [requestAnimationFrame] loop; never stops. *)
val raf_loop : (float -> unit) -> unit

val interval : ms:float -> (unit -> unit) -> unit
val timeout : ms:float -> (unit -> unit) -> unit

module Ws : sig
  type t

  val connect
    :  path:string
    -> on_open:(unit -> unit)
    -> on_message:(string -> unit)
    -> on_close:(unit -> unit)
    -> t

  val send : t -> string -> unit
  val is_open : t -> bool
end

val location_search_param : string -> string option
val replace_url_query : string -> unit
val page_origin_path : unit -> string

(** POST [file] bytes to [url] with its own mime as [Content-Type]. *)
val upload_file
  :  url:string
  -> file:Js.Unsafe.any
  -> on_result:(bool -> unit)
  -> unit

val file_of_input : El.t -> Js.Unsafe.any option
val file_mime : Js.Unsafe.any -> string
val file_size : Js.Unsafe.any -> float
val storage_get : string -> string option
val storage_set : string -> string -> unit
val device_pixel_ratio : unit -> float
val window_inner_size : unit -> float * float
val select_input_text : El.t -> unit

(** Media-element helpers for the prank video (see {!Prank} for the
    autoplay "blessing" dance). *)
val set_prop_bool : El.t -> string -> bool -> unit

val set_prop_float : El.t -> string -> float -> unit
val set_prop_string : El.t -> string -> string -> unit
val call0 : El.t -> string -> unit

(** Call a method returning a promise (e.g. [video.play()]); [on_rejected]
    fires if the browser blocks it. *)
val call0_promise : El.t -> string -> on_rejected:(unit -> unit) -> unit
