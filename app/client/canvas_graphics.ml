open! Core
open Js_of_ocaml

(* js_of_ocaml 6 types canvas numerics as [Js.number Js.t]; [n]/[f] convert
   at the boundary so the API stays plain [float]. *)
let n = Js.number_of_float

type t =
  { canvas : Dom_html.canvasElement Js.t
  ; ctx : Dom_html.canvasRenderingContext2D Js.t
  ; mutable color : int
  ; mutable current : float * float
  }

let attach canvas =
  { canvas; ctx = canvas##getContext Dom_html._2d_; color = 0; current = 0., 0. }

let canvas t = t.canvas

let css_of_color color = Printf.sprintf "#%06x" (color land 0xFFFFFF)

let apply_color t =
  let css = Js.string (css_of_color t.color) in
  t.ctx##.fillStyle := css;
  t.ctx##.strokeStyle := css

let begin_frame t ~width ~height ~scale ~dpr =
  let backing = dpr *. scale in
  t.canvas##.width := Int.of_float (width *. backing);
  t.canvas##.height := Int.of_float (height *. backing);
  t.canvas##.style##.width := Js.string (Printf.sprintf "%gpx" (width *. scale));
  t.canvas##.style##.height := Js.string (Printf.sprintf "%gpx" (height *. scale));
  t.ctx##setTransform (n backing) (n 0.) (n 0.) (n backing) (n 0.) (n 0.);
  t.ctx##clearRect (n 0.) (n 0.) (n width) (n height)

let rgb r g b = (r lsl 16) lor (g lsl 8) lor b

let set_color t color =
  t.color <- color;
  apply_color t

let set_alpha t alpha = t.ctx##.globalAlpha := n alpha
let fill_rect t ~x ~y ~width ~height = t.ctx##fillRect (n x) (n y) (n width) (n height)

let draw_rect t ~x ~y ~width ~height ~line_width =
  t.ctx##.lineWidth := n line_width;
  t.ctx##strokeRect (n x) (n y) (n width) (n height)

let circle_path t ~x ~y ~radius =
  t.ctx##beginPath;
  t.ctx##arc (n x) (n y) (n radius) (n 0.) (n (2. *. Float.pi)) Js._false

let fill_circle t ~x ~y ~radius =
  circle_path t ~x ~y ~radius;
  t.ctx##fill

let draw_circle t ~x ~y ~radius ~line_width =
  circle_path t ~x ~y ~radius;
  t.ctx##.lineWidth := n line_width;
  t.ctx##stroke

let moveto t ~x ~y = t.current <- x, y

let lineto t ~x ~y ~line_width =
  let from_x, from_y = t.current in
  t.ctx##beginPath;
  t.ctx##moveTo (n from_x) (n from_y);
  t.ctx##lineTo (n x) (n y);
  t.ctx##.lineWidth := n line_width;
  t.ctx##.lineCap := Js.string "round";
  t.ctx##stroke;
  t.current <- x, y

let font_string ~size ~weight ~mono =
  let family =
    match mono with
    | true -> "ui-monospace, 'SF Mono', Menlo, Consolas, monospace"
    | false ->
      "'Arial Rounded MT Bold', ui-rounded, 'Segoe UI', system-ui, sans-serif"
  in
  Printf.sprintf "%s %gpx %s" weight size family

let text t string_ ~x ~y ~size ?(weight = "600") ?(align = "left") ?(mono = false) () =
  t.ctx##.font := Js.string (font_string ~size ~weight ~mono);
  t.ctx##.textAlign := Js.string align;
  t.ctx##.textBaseline := Js.string "middle";
  t.ctx##fillText (Js.string string_) (n x) (n y)

let draw_string t string_ ~size =
  let x, y = t.current in
  text t string_ ~x ~y ~size ()

let round_rect_path t ~x ~y ~width ~height ~radius =
  let radius = Float.min radius (Float.min (width /. 2.) (height /. 2.)) in
  let ctx = t.ctx in
  ctx##beginPath;
  ctx##moveTo (n (x +. radius)) (n y);
  ctx##arcTo (n (x +. width)) (n y) (n (x +. width)) (n (y +. height)) (n radius);
  ctx##arcTo (n (x +. width)) (n (y +. height)) (n x) (n (y +. height)) (n radius);
  ctx##arcTo (n x) (n (y +. height)) (n x) (n y) (n radius);
  ctx##arcTo (n x) (n y) (n (x +. width)) (n y) (n radius);
  ctx##closePath

let fill_round_rect t ~x ~y ~width ~height ~radius =
  round_rect_path t ~x ~y ~width ~height ~radius;
  t.ctx##fill

let draw_round_rect t ~x ~y ~width ~height ~radius ~line_width =
  round_rect_path t ~x ~y ~width ~height ~radius;
  t.ctx##.lineWidth := n line_width;
  t.ctx##stroke

let polyline t points ~line_width =
  match points with
  | [] | [ _ ] -> ()
  | (x0, y0) :: rest ->
    let ctx = t.ctx in
    ctx##beginPath;
    ctx##moveTo (n x0) (n y0);
    List.iter rest ~f:(fun (x, y) -> ctx##lineTo (n x) (n y));
    ctx##.lineWidth := n line_width;
    ctx##.lineJoin := Js.string "round";
    ctx##.lineCap := Js.string "round";
    ctx##stroke

(* The source's backing store is dpr*scale bigger than design units, so the
   blit must state its destination size or it would double-scale. Five-arg
   [drawImage] via [Js.Unsafe]: the typed API lacks the canvas+size
   overload. *)
let blit t source ~width ~height =
  Js.Unsafe.meth_call
    t.ctx
    "drawImage"
    [| Js.Unsafe.inject source
     ; Js.Unsafe.inject 0.
     ; Js.Unsafe.inject 0.
     ; Js.Unsafe.inject width
     ; Js.Unsafe.inject height
    |]
  |> (ignore : Js.Unsafe.any -> unit)
