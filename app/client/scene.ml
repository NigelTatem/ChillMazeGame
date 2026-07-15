open! Core
open Js_of_ocaml
module G = Canvas_graphics
module Geometry = Knot_maze.Geometry
module Level_spec = Knot_maze.Level_spec
module Protocol = Knot_protocol.Protocol

type t =
  { g : G.t
  ; mutable static_key : string
  ; mutable static_layer : Dom_html.canvasElement Js.t option
  }

let create g = { g; static_key = ""; static_layer = None }

module Frame = struct
  type t =
    { geometry : Geometry.t
    ; room : Protocol.Room_info.t option
    ; my_slot : int
    ; armed : bool array
    ; exit_unlocked : bool
    ; pals : Protocol.Pal_position.t list
    ; mouse : float * float
    ; my_live : bool
    ; elapsed_seconds : float
    ; show_stripes : bool
    ; scale : float
    ; dpr : float
    }
end

let panel_padding = 10.
let stripe_offset_step = 3.
let stripe_width = 2.5
let pinch_halo = 3.

let fill_box g (box : Geometry.Rect.t) =
  G.fill_rect g ~x:box.x ~y:box.y ~width:box.width ~height:box.height

(* Who walks each route, for stripe colors: plates by owner, exit by the
   runner. [None] (auto-armed plate) draws no stripe. *)
let route_owner (room : Protocol.Room_info.t option) (goal : Geometry.Goal.t) =
  match room with
  | None -> None
  | Some room ->
    (match goal with
     | Exit -> room.runner
     | Plate index -> List.nth room.plate_owners index |> Option.join)

let footer_line (spec : Level_spec.t) =
  let pinch_text =
    match spec.pinch with
    | None -> "no pinch"
    | Some width -> [%string "pinch %{width#Float}px"]
  in
  [%string
    "grid %{spec.grid_width#Int}x%{spec.grid_height#Int} · corridor \
     %{spec.corridor#Float}px · %{pinch_text} · %{spec.dead_ends#Int} dead ends"]

let paint_static g (frame : Frame.t) =
  let geometry = frame.geometry in
  let spec = Geometry.spec geometry in
  G.set_alpha g 1.;
  G.set_color g Theme.paper;
  G.fill_rect g ~x:0. ~y:0. ~width:Geometry.canvas_width ~height:Geometry.canvas_height;
  (* Walls: one dark slab; corridors are carved out of it below. *)
  let panel = Geometry.frame_box geometry in
  G.set_color g Theme.ink;
  G.fill_round_rect
    g
    ~x:(panel.x -. panel_padding)
    ~y:(panel.y -. panel_padding)
    ~width:(panel.width +. (2. *. panel_padding))
    ~height:(panel.height +. (2. *. panel_padding))
    ~radius:12.;
  G.set_color g Theme.corridor;
  List.iter (Geometry.corridor_boxes geometry) ~f:(fill_box g);
  (* Pinches: bright gold halo around the squeezed doorway. *)
  List.iter (Geometry.pinch_boxes geometry) ~f:(fun box ->
    G.set_color g Theme.gold;
    G.set_alpha g 0.9;
    G.draw_round_rect
      g
      ~x:(box.x -. pinch_halo)
      ~y:(box.y -. pinch_halo)
      ~width:(box.width +. (2. *. pinch_halo))
      ~height:(box.height +. (2. *. pinch_halo))
      ~radius:2.5
      ~line_width:2.;
    G.set_alpha g 1.);
  (* Route stripes: each pal's thread through the shared labyrinth. *)
  (match frame.show_stripes with
   | false -> ()
   | true ->
     Array.iter (Geometry.routes geometry) ~f:(fun route ->
       match route_owner frame.room route.goal with
       | None -> ()
       | Some slot ->
         let offset = (Float.of_int slot -. 1.5) *. stripe_offset_step in
         let points =
           List.map route.cells ~f:(fun cell ->
             let x, y = Geometry.cell_center geometry cell in
             x +. offset, y +. offset)
         in
         G.set_color g (Theme.pal_color ~slot);
         G.set_alpha g 0.5;
         G.polyline g points ~line_width:stripe_width);
     G.set_alpha g 1.);
  (* The hearth. *)
  let start = Geometry.start_box geometry in
  G.set_color g Theme.white;
  G.fill_round_rect
    g
    ~x:start.x
    ~y:start.y
    ~width:start.width
    ~height:start.height
    ~radius:6.;
  G.set_color g Theme.ink;
  G.draw_round_rect
    g
    ~x:start.x
    ~y:start.y
    ~width:start.width
    ~height:start.height
    ~radius:6.
    ~line_width:2.;
  let start_cx, start_cy = Geometry.Rect.center start in
  G.text g "START" ~x:start_cx ~y:start_cy ~size:9. ~weight:"700" ~align:"center" ~mono:true ();
  (* Atlas-card footer. *)
  G.set_color g Theme.muted;
  G.text
    g
    (footer_line spec)
    ~x:24.
    ~y:(Geometry.canvas_height -. 8.)
    ~size:9.
    ~align:"left"
    ~mono:true
    ()

let static_layer t (frame : Frame.t) =
  let spec = Geometry.spec frame.geometry in
  let roles_key =
    match frame.room with
    | None -> "?"
    | Some room ->
      let owner = function
        | None -> "-"
        | Some slot -> Int.to_string slot
      in
      owner room.runner ^ String.concat ~sep:"" (List.map room.plate_owners ~f:owner)
  in
  let key =
    [%string
      "%{spec.index#Int}|%{frame.scale#Float}|%{frame.dpr#Float}|%{frame.show_stripes#Bool}|%{roles_key}"]
  in
  match t.static_layer with
  | Some layer when String.equal key t.static_key -> layer
  | Some _ | None ->
    let canvas = Browser.create_canvas () in
    let g = G.attach canvas in
    G.begin_frame
      g
      ~width:Geometry.canvas_width
      ~height:Geometry.canvas_height
      ~scale:frame.scale
      ~dpr:frame.dpr;
    paint_static g frame;
    t.static_key <- key;
    t.static_layer <- Some canvas;
    canvas

let name_of_slot (room : Protocol.Room_info.t option) slot =
  let fallback = Protocol.Pals.canonical_name ~slot in
  match room with
  | None -> fallback
  | Some room ->
    List.find_map room.players ~f:(fun player ->
      match player.slot = slot with
      | true -> Some player.name
      | false -> None)
    |> Option.value ~default:fallback

let draw_eyes g ~x ~y ~radius =
  G.set_color g Theme.white;
  let eye_r = radius *. 0.22 in
  G.fill_circle g ~x:(x -. (radius *. 0.35)) ~y:(y -. (radius *. 0.2)) ~radius:eye_r;
  G.fill_circle g ~x:(x +. (radius *. 0.35)) ~y:(y -. (radius *. 0.2)) ~radius:eye_r

let draw_pal g ~x ~y ~slot ~is_live ~name ~is_self =
  let color = Theme.pal_color ~slot in
  (match is_live with
   | true ->
     G.set_color g color;
     G.fill_circle g ~x ~y ~radius:Knot_maze.Geometry.dot_radius;
     G.set_color g Theme.ink;
     G.draw_circle g ~x ~y ~radius:Knot_maze.Geometry.dot_radius ~line_width:1.;
     draw_eyes g ~x ~y ~radius:Knot_maze.Geometry.dot_radius
   | false ->
     G.set_alpha g 0.5;
     G.set_color g color;
     G.draw_circle g ~x ~y ~radius:Knot_maze.Geometry.dot_radius ~line_width:1.5;
     G.set_alpha g 1.);
  (match is_self with
   | false -> ()
   | true ->
     G.set_alpha g 0.6;
     G.set_color g color;
     G.draw_circle g ~x ~y ~radius:(Knot_maze.Geometry.dot_radius +. 3.5) ~line_width:1.2;
     G.set_alpha g 1.);
  G.set_color g color;
  G.text g name ~x ~y:(y -. 12.) ~size:8. ~weight:"700" ~align:"center" ()

let draw_plates g (frame : Frame.t) =
  let geometry = frame.geometry in
  Array.iteri (Geometry.plate_boxes geometry) ~f:(fun index box ->
    let owner =
      match frame.room with
      | None -> None
      | Some room -> List.nth room.plate_owners index |> Option.join
    in
    let color =
      match owner with
      | Some slot -> Theme.pal_color ~slot
      | None -> Theme.muted
    in
    let armed = Array.length frame.armed > index && frame.armed.(index) in
    let cx, cy = Geometry.Rect.center box in
    (match armed with
     | true ->
       G.set_color g (Theme.lighten color ~amount:0.35);
       G.fill_round_rect g ~x:box.x ~y:box.y ~width:box.width ~height:box.height ~radius:3.;
       G.set_color g color;
       G.draw_round_rect
         g
         ~x:(box.x -. 1.5)
         ~y:(box.y -. 1.5)
         ~width:(box.width +. 3.)
         ~height:(box.height +. 3.)
         ~radius:4.
         ~line_width:1.5;
       (* It lights up and gets a little face. *)
       G.set_color g Theme.ink;
       let eye_r = Float.max 1. (box.width *. 0.07) in
       G.fill_circle g ~x:(cx -. (box.width *. 0.18)) ~y:cy ~radius:eye_r;
       G.fill_circle g ~x:(cx +. (box.width *. 0.18)) ~y:cy ~radius:eye_r
     | false ->
       G.set_alpha g 0.9;
       G.set_color g color;
       G.fill_round_rect g ~x:box.x ~y:box.y ~width:box.width ~height:box.height ~radius:3.;
       G.set_color g Theme.ink;
       G.set_alpha g 0.25;
       G.fill_circle g ~x:cx ~y:cy ~radius:(Float.max 1.2 (box.width *. 0.1));
       G.set_alpha g 1.))

let draw_exit g (frame : Frame.t) =
  let box = Geometry.exit_box frame.geometry in
  let cx, cy = Geometry.Rect.center box in
  match frame.exit_unlocked with
  | false ->
    G.set_color g Theme.ink;
    G.fill_round_rect g ~x:box.x ~y:box.y ~width:box.width ~height:box.height ~radius:3.;
    G.set_color g Theme.red;
    G.draw_round_rect g ~x:box.x ~y:box.y ~width:box.width ~height:box.height ~radius:3. ~line_width:1.5;
    (* Lock bar. *)
    G.fill_rect
      g
      ~x:(box.x +. (box.width *. 0.25))
      ~y:(cy -. Float.max 1. (box.height *. 0.08))
      ~width:(box.width *. 0.5)
      ~height:(Float.max 2. (box.height *. 0.16))
  | true ->
    G.set_alpha g 0.35;
    G.set_color g Theme.warm_red;
    G.draw_round_rect
      g
      ~x:(box.x -. 3.)
      ~y:(box.y -. 3.)
      ~width:(box.width +. 6.)
      ~height:(box.height +. 6.)
      ~radius:5.
      ~line_width:3.;
    G.set_alpha g 1.;
    G.set_color g Theme.warm_red;
    G.fill_round_rect g ~x:box.x ~y:box.y ~width:box.width ~height:box.height ~radius:3.;
    (* Open doorway. *)
    G.set_color g Theme.corridor;
    G.set_alpha g 0.9;
    G.fill_round_rect
      g
      ~x:(cx -. (box.width *. 0.2))
      ~y:(cy -. (box.height *. 0.15))
      ~width:(box.width *. 0.4)
      ~height:(box.height *. 0.65)
      ~radius:2.;
    G.set_alpha g 1.

let hud_center_x = Geometry.canvas_width /. 2.

let draw_hud g (frame : Frame.t) =
  let spec = Geometry.spec frame.geometry in
  let level_label = Printf.sprintf "%02d" spec.index in
  G.set_color g Theme.red;
  G.text g level_label ~x:24. ~y:28. ~size:24. ~weight:"800" ~align:"left" ();
  G.set_color g Theme.ink;
  G.text g spec.name ~x:66. ~y:28. ~size:20. ~weight:"800" ~align:"left" ();
  G.set_color g Theme.muted;
  G.text
    g
    "arm every plate · then the runner escapes · kiss a wall and everyone pays"
    ~x:66.
    ~y:44.
    ~size:9.
    ~align:"left"
    ~mono:true
    ();
  (* Plate pips + exit pip. *)
  let pip_y = 26. in
  Array.iteri (Geometry.plate_boxes frame.geometry) ~f:(fun index _box ->
    let x = hud_center_x -. 40. +. (Float.of_int index *. 26.) in
    let owner =
      match frame.room with
      | None -> None
      | Some room -> List.nth room.plate_owners index |> Option.join
    in
    let color =
      match owner with
      | Some slot -> Theme.pal_color ~slot
      | None -> Theme.muted
    in
    G.set_color g color;
    let armed = Array.length frame.armed > index && frame.armed.(index) in
    (match armed with
     | true -> G.fill_circle g ~x ~y:pip_y ~radius:8.
     | false -> G.draw_circle g ~x ~y:pip_y ~radius:8. ~line_width:2.));
  let exit_x = hud_center_x -. 40. +. (3. *. 26.) +. 4. in
  G.set_color g Theme.red;
  (match frame.exit_unlocked with
   | true -> G.fill_round_rect g ~x:(exit_x -. 8.) ~y:(pip_y -. 8.) ~width:16. ~height:16. ~radius:4.
   | false ->
     G.draw_round_rect
       g
       ~x:(exit_x -. 8.)
       ~y:(pip_y -. 8.)
       ~width:16.
       ~height:16.
       ~radius:4.
       ~line_width:2.);
  (* Par and the running clock. *)
  let par = spec.par_seconds in
  G.set_color g Theme.muted;
  G.text g [%string "par %{par#Int}s"] ~x:876. ~y:18. ~size:10. ~align:"right" ~mono:true ();
  let elapsed = Int.of_float frame.elapsed_seconds in
  let over_par = elapsed > par in
  G.set_color
    g
    (match over_par with
     | true -> Theme.red
     | false -> Theme.ink);
  G.text
    g
    (Printf.sprintf "%d:%02d" (elapsed / 60) (elapsed % 60))
    ~x:876.
    ~y:38.
    ~size:18.
    ~weight:"800"
    ~align:"right"
    ~mono:true
    ()

let draw t (frame : Frame.t) =
  let g = t.g in
  G.begin_frame
    g
    ~width:Geometry.canvas_width
    ~height:Geometry.canvas_height
    ~scale:frame.scale
    ~dpr:frame.dpr;
  G.blit
    g
    (static_layer t frame)
    ~width:Geometry.canvas_width
    ~height:Geometry.canvas_height;
  draw_plates g frame;
  draw_exit g frame;
  draw_hud g frame;
  (* Other pals, interpolated. *)
  List.iter frame.pals ~f:(fun pal ->
    draw_pal
      g
      ~x:pal.x
      ~y:pal.y
      ~slot:pal.slot
      ~is_live:pal.is_live
      ~name:(name_of_slot frame.room pal.slot)
      ~is_self:false);
  (* Me, straight from the mouse. *)
  let mouse_x, mouse_y = frame.mouse in
  (match frame.my_slot >= 0 with
   | false -> ()
   | true ->
     draw_pal
       g
       ~x:mouse_x
       ~y:mouse_y
       ~slot:frame.my_slot
       ~is_live:frame.my_live
       ~name:(name_of_slot frame.room frame.my_slot)
       ~is_self:true);
  (* Nudge ghosts toward the hearth. *)
  (match frame.my_live with
   | true -> ()
   | false ->
     let start = Geometry.start_box frame.geometry in
     let cx, (_ : float) = Geometry.Rect.center start in
     let pulse = 0.55 +. (0.45 *. Float.sin (frame.elapsed_seconds *. 4.)) in
     G.set_alpha g pulse;
     G.set_color g Theme.gold;
     G.text
       g
       "meet at START"
       ~x:cx
       ~y:(start.y -. 12.)
       ~size:11.
       ~weight:"800"
       ~align:"center"
       ();
     G.set_alpha g 1.);
  (* Who is still ghosting, bottom right. *)
  let ghosts =
    List.filter_map frame.pals ~f:(fun pal ->
      match pal.is_live with
      | true -> None
      | false -> Some (name_of_slot frame.room pal.slot))
  in
  let ghosts =
    match frame.my_live with
    | true -> ghosts
    | false -> "you" :: ghosts
  in
  match ghosts with
  | [] -> ()
  | _ :: _ ->
    G.set_color g Theme.muted;
    G.text
      g
      [%string "waiting: %{String.concat ~sep:\", \" ghosts}"]
      ~x:876.
      ~y:(Geometry.canvas_height -. 8.)
      ~size:9.
      ~align:"right"
      ~mono:true
      ()
