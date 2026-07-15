open! Core
open Js_of_ocaml

module El = struct
  type t = Dom_html.element Js.t
end

let document = Dom_html.document

let by_id_exn id =
  match Dom_html.getElementById_opt id with
  | Some element -> element
  | None -> raise_s [%message "Browser.by_id_exn: missing element" (id : string)]

let by_id_opt id = Dom_html.getElementById_opt id

let canvas_exn id =
  match Dom_html.getElementById_coerce id Dom_html.CoerceTo.canvas with
  | Some canvas -> canvas
  | None -> raise_s [%message "Browser.canvas_exn: not a canvas" (id : string)]

let ctx_2d canvas = canvas##getContext Dom_html._2d_
let create_canvas () = Dom_html.createCanvas document
let set_html element html = element##.innerHTML := Js.string html
let set_text element text = element##.textContent := Js.some (Js.string text)

let class_list_call element verb name =
  Js.Unsafe.meth_call
    (Js.Unsafe.get element (Js.string "classList"))
    verb
    [| Js.Unsafe.inject (Js.string name) |]
  |> (ignore : Js.Unsafe.any -> unit)

let add_class element name = class_list_call element "add" name
let remove_class element name = class_list_call element "remove" name
let toggle_class element name = class_list_call element "toggle" name

let append_html element html =
  Js.Unsafe.meth_call
    element
    "insertAdjacentHTML"
    [| Js.Unsafe.inject (Js.string "beforeend"); Js.Unsafe.inject (Js.string html) |]
  |> (ignore : Js.Unsafe.any -> unit)

let remove_element element =
  Js.Unsafe.meth_call element "remove" [||] |> (ignore : Js.Unsafe.any -> unit)

let exec_copy () =
  Js.Unsafe.meth_call
    document
    "execCommand"
    [| Js.Unsafe.inject (Js.string "copy") |]
  |> (ignore : Js.Unsafe.any -> unit)

let set_screen name =
  Js.Unsafe.set
    (Js.Unsafe.get document##.body (Js.string "dataset"))
    (Js.string "screen")
    (Js.string name)

let set_prop_bool element prop value =
  Js.Unsafe.set element (Js.string prop) (Js.bool value)

let set_prop_float element prop (value : float) =
  Js.Unsafe.set element (Js.string prop) value

let set_prop_string element prop value =
  Js.Unsafe.set element (Js.string prop) (Js.string value)

let set_disabled element disabled = set_prop_bool element "disabled" disabled

let input_value element =
  Js.to_string (Js.Unsafe.get element (Js.string "value"))

let set_input_value element value = set_prop_string element "value" value
let is_checked element = Js.to_bool (Js.Unsafe.get element (Js.string "checked"))
let set_checked element value = set_prop_bool element "checked" value

let listen_target target event handler =
  Js.Unsafe.meth_call
    target
    "addEventListener"
    [| Js.Unsafe.inject (Js.string event)
     ; Js.Unsafe.inject (Js.Unsafe.callback (fun ev -> handler ev))
    |]
  |> (ignore : Js.Unsafe.any -> unit)

let listen element event handler = listen_target (Js.Unsafe.inject element) event handler
let listen_window event handler = listen_target (Js.Unsafe.inject Dom_html.window) event handler
let listen_document event handler = listen_target (Js.Unsafe.inject document) event handler
let on_click element f = listen element "click" (fun _event -> f ())
let on_change element f = listen element "change" (fun _event -> f ())

let event_client_xy event =
  let x : float = Js.Unsafe.get event (Js.string "clientX") in
  let y : float = Js.Unsafe.get event (Js.string "clientY") in
  x, y

let bounding_rect element =
  let rect = Js.Unsafe.meth_call element "getBoundingClientRect" [||] in
  let get name : float = Js.Unsafe.get rect (Js.string name) in
  get "left", get "top", get "width", get "height"

let now_ms () : float =
  Js.Unsafe.meth_call
    (Js.Unsafe.get Js.Unsafe.global (Js.string "performance"))
    "now"
    [||]

let raf_loop f =
  let rec schedule () =
    Dom_html.window##requestAnimationFrame
      (Js.wrap_callback (fun timestamp ->
         f (Js.float_of_number timestamp);
         schedule ()))
    |> (ignore : Dom_html.animation_frame_request_id -> unit)
  in
  schedule ()

let interval ~ms f =
  Dom_html.window##setInterval (Js.wrap_callback (fun () -> f ())) (Js.number_of_float ms)
  |> (ignore : Dom_html.interval_id -> unit)

let timeout ~ms f =
  Dom_html.window##setTimeout (Js.wrap_callback (fun () -> f ())) (Js.number_of_float ms)
  |> (ignore : Dom_html.timeout_id -> unit)

module Ws = struct
  type t = WebSockets.webSocket Js.t

  let connect ~path ~on_open ~on_message ~on_close =
    let location = Dom_html.window##.location in
    let scheme =
      match String.equal (Js.to_string location##.protocol) "https:" with
      | true -> "wss:"
      | false -> "ws:"
    in
    let url = scheme ^ "//" ^ Js.to_string location##.host ^ path in
    let ws = new%js WebSockets.webSocket (Js.string url) in
    ws##.onopen
    := Dom.handler (fun _event ->
         on_open ();
         Js._true);
    ws##.onmessage
    := Dom.handler (fun event ->
         on_message (Js.to_string event##.data);
         Js._true);
    ws##.onclose
    := Dom.handler (fun _event ->
         on_close ();
         Js._true);
    ws

  let send t text =
    match t##.readyState with
    | WebSockets.OPEN -> t##send (Js.string text)
    | WebSockets.CONNECTING | WebSockets.CLOSING | WebSockets.CLOSED -> ()

  let is_open t =
    match t##.readyState with
    | WebSockets.OPEN -> true
    | WebSockets.CONNECTING | WebSockets.CLOSING | WebSockets.CLOSED -> false
end

let location_search_param name =
  let search = Js.to_string Dom_html.window##.location##.search in
  let search = String.chop_prefix_if_exists search ~prefix:"?" in
  String.split search ~on:'&'
  |> List.find_map ~f:(fun pair ->
    match String.lsplit2 pair ~on:'=' with
    | Some (key, value) when String.equal key name -> Some value
    | Some _ | None -> None)

let replace_url_query query =
  Js.Unsafe.meth_call
    (Js.Unsafe.get Dom_html.window (Js.string "history"))
    "replaceState"
    [| Js.Unsafe.inject Js.null
     ; Js.Unsafe.inject (Js.string "")
     ; Js.Unsafe.inject (Js.string query)
    |]
  |> (ignore : Js.Unsafe.any -> unit)

let page_origin_path () =
  let location = Dom_html.window##.location in
  Js.to_string location##.protocol
  ^ "//"
  ^ Js.to_string location##.host
  ^ Js.to_string location##.pathname

let upload_file ~url ~file ~on_result =
  let xhr =
    Js.Unsafe.new_obj (Js.Unsafe.get Js.Unsafe.global (Js.string "XMLHttpRequest")) [||]
  in
  Js.Unsafe.meth_call
    xhr
    "open"
    [| Js.Unsafe.inject (Js.string "POST"); Js.Unsafe.inject (Js.string url) |]
  |> (ignore : Js.Unsafe.any -> unit);
  listen_target (Js.Unsafe.inject xhr) "load" (fun _event ->
    let status : float = Js.Unsafe.get xhr (Js.string "status") in
    on_result (Float.( >= ) status 200. && Float.( < ) status 300.));
  listen_target (Js.Unsafe.inject xhr) "error" (fun _event -> on_result false);
  Js.Unsafe.meth_call xhr "send" [| Js.Unsafe.inject file |]
  |> (ignore : Js.Unsafe.any -> unit)

let file_of_input element =
  let files = Js.Unsafe.get element (Js.string "files") in
  let length : float = Js.Unsafe.get files (Js.string "length") in
  match Float.( > ) length 0. with
  | false -> None
  | true -> Some (Js.Unsafe.meth_call files "item" [| Js.Unsafe.inject 0 |])

let file_mime file = Js.to_string (Js.Unsafe.get file (Js.string "type"))
let file_size file : float = Js.Unsafe.get file (Js.string "size")

(* [Js.Unsafe.get] hands back plain ['a]; these check the JS-level facts. *)
let is_undefined (value : Js.Unsafe.any) =
  phys_equal value (Js.Unsafe.pure_js_expr "undefined")

let is_null (value : Js.Unsafe.any) = phys_equal value (Js.Unsafe.pure_js_expr "null")
let is_present value = (not (is_undefined value)) && not (is_null value)

let storage () = Js.Unsafe.get Js.Unsafe.global (Js.string "localStorage")

let storage_get key =
  match is_present (storage ()) with
  | false -> None
  | true ->
    let value = Js.Unsafe.meth_call (storage ()) "getItem" [| Js.Unsafe.inject (Js.string key) |] in
    (match is_present value with
     | false -> None
     | true -> Some (Js.to_string (Js.Unsafe.coerce value)))

let storage_set key value =
  match is_present (storage ()) with
  | false -> ()
  | true ->
    Js.Unsafe.meth_call
      (storage ())
      "setItem"
      [| Js.Unsafe.inject (Js.string key); Js.Unsafe.inject (Js.string value) |]
    |> (ignore : Js.Unsafe.any -> unit)

let device_pixel_ratio () =
  let ratio : float = Js.Unsafe.get Dom_html.window (Js.string "devicePixelRatio") in
  match Float.( > ) ratio 0. with
  | true -> ratio
  | false -> 1.

let window_inner_size () =
  let width : float = Js.Unsafe.get Dom_html.window (Js.string "innerWidth") in
  let height : float = Js.Unsafe.get Dom_html.window (Js.string "innerHeight") in
  width, height

let select_input_text element =
  Js.Unsafe.meth_call element "select" [||] |> (ignore : Js.Unsafe.any -> unit)

let call0 element name =
  Js.Unsafe.meth_call element name [||] |> (ignore : Js.Unsafe.any -> unit)

let call0_promise element name ~on_rejected =
  let promise = Js.Unsafe.meth_call element name [||] in
  match is_present promise with
  | false -> ()
  | true ->
    Js.Unsafe.meth_call
      promise
      "catch"
      [| Js.Unsafe.inject (Js.Unsafe.callback (fun _reason -> on_rejected ())) |]
    |> (ignore : Js.Unsafe.any -> unit)
