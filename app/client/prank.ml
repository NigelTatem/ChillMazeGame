open! Core
module G = Canvas_graphics

type t =
  { overlay : Browser.El.t
  ; video : Browser.El.t
  ; caption : Browser.El.t
  ; dance : G.t
  ; audio : Audio.t
  ; mutable active : bool
  ; mutable dancing : bool
  }

let create ~audio =
  { overlay = Browser.by_id_exn "prank-overlay"
  ; video = Browser.by_id_exn "prank-video"
  ; caption = Browser.by_id_exn "prank-caption"
  ; dance = G.attach (Browser.canvas_exn "dance-canvas")
  ; audio
  ; active = false
  ; dancing = false
  }

let bless t =
  Browser.set_prop_bool t.video "muted" true;
  Browser.call0_promise t.video "play" ~on_rejected:(fun () -> ());
  Browser.timeout ~ms:80. (fun () -> Browser.call0 t.video "pause")

let is_active t = t.active

(* Warm pastels cycled slowly behind the dancer; no strobing. *)
let dance_backdrop = [| 0xF3E9D2; 0xF6DDC4; 0xEFD9E4; 0xDCE7D2 |]

let draw_dancer t ~time_ms ~width ~height =
  let g = t.dance in
  let backdrop =
    dance_backdrop.(Int.of_float (time_ms /. 900.) % Array.length dance_backdrop)
  in
  G.set_color g backdrop;
  G.fill_rect g ~x:0. ~y:0. ~width ~height;
  let cx = width /. 2. in
  let cy = height /. 2. in
  let beat = time_ms /. 210. in
  let bob = Float.sin beat *. 18. in
  let sway = Float.sin (beat /. 2.) *. 30. in
  let ink = Theme.ink in
  G.set_color g ink;
  (* Head. *)
  G.fill_circle g ~x:(cx +. (sway /. 2.)) ~y:(cy -. 150. +. bob) ~radius:44.;
  (* Eyes: the little-face motif, scaled up. *)
  G.set_color g Theme.paper;
  G.fill_circle g ~x:(cx +. (sway /. 2.) -. 14.) ~y:(cy -. 158. +. bob) ~radius:6.;
  G.fill_circle g ~x:(cx +. (sway /. 2.) +. 14.) ~y:(cy -. 158. +. bob) ~radius:6.;
  G.set_color g ink;
  (* Torso. *)
  G.moveto g ~x:(cx +. (sway /. 2.)) ~y:(cy -. 106. +. bob);
  G.lineto g ~x:cx ~y:(cy +. 30. +. (bob /. 2.)) ~line_width:12.;
  (* Arms flail in opposite phase. *)
  let arm phase =
    let reach = Float.sin ((beat *. 2.) +. phase) in
    G.moveto g ~x:(cx +. (sway /. 4.)) ~y:(cy -. 70. +. bob);
    G.lineto
      g
      ~x:(cx +. (reach *. 110.))
      ~y:(cy -. 110. +. (Float.cos ((beat *. 2.) +. phase) *. 60.))
      ~line_width:10.
  in
  arm 0.;
  arm Float.pi;
  (* Legs kick. *)
  let leg phase =
    let kick = Float.sin ((beat *. 2.) +. phase) in
    G.moveto g ~x:cx ~y:(cy +. 30. +. (bob /. 2.));
    G.lineto g ~x:(cx +. (kick *. 70.)) ~y:(cy +. 140.) ~line_width:10.
  in
  leg (Float.pi /. 2.);
  leg (Float.pi *. 1.5);
  G.set_color g Theme.red;
  G.text
    g
    "dancing-friend.mp4 not found — enjoy the understudy"
    ~x:cx
    ~y:(height -. 60.)
    ~size:16.
    ~weight:"700"
    ~align:"center"
    ();
  G.set_color g Theme.muted;
  G.text
    g
    "(upload a real clip in the lobby)"
    ~x:cx
    ~y:(height -. 34.)
    ~size:12.
    ~align:"center"
    ~mono:true
    ()

let dance_canvas_el t : Browser.El.t = (G.canvas t.dance :> Browser.El.t)

let start_dance t =
  t.dancing <- true;
  Browser.remove_class (dance_canvas_el t) "hidden";
  Audio.dance_start t.audio;
  let rec frame () =
    match t.dancing with
    | false -> ()
    | true ->
      let width, height = Browser.window_inner_size () in
      G.begin_frame t.dance ~width ~height ~scale:1. ~dpr:(Browser.device_pixel_ratio ());
      draw_dancer t ~time_ms:(Browser.now_ms ()) ~width ~height;
      Browser.timeout ~ms:33. frame
  in
  frame ()

let stop_dance t =
  t.dancing <- false;
  Audio.dance_stop t.audio

let show t ~clip_url ~caption ~on_done =
  t.active <- true;
  Browser.set_text t.caption caption;
  Browser.remove_class t.overlay "hidden";
  (match clip_url with
   | Some url ->
     Browser.add_class (dance_canvas_el t) "hidden";
     Browser.remove_class t.video "hidden";
     Browser.set_prop_string t.video "src" url;
     Browser.set_prop_bool t.video "muted" false;
     Browser.set_prop_float t.video "volume" 1.0;
     Browser.call0_promise t.video "play" ~on_rejected:(fun () ->
       (* Unmuted autoplay refused: hide the silent video, dance instead. *)
       Browser.add_class t.video "hidden";
       start_dance t)
   | None ->
     Browser.add_class t.video "hidden";
     start_dance t);
  Browser.timeout
    ~ms:(Knot_protocol.Protocol.Timing.prank_seconds *. 1000.)
    (fun () ->
      Browser.call0 t.video "pause";
      Browser.set_prop_string t.video "src" "";
      Browser.add_class t.video "hidden";
      Browser.add_class (dance_canvas_el t) "hidden";
      stop_dance t;
      Browser.add_class t.overlay "hidden";
      t.active <- false;
      on_done ())
