(* All Graphics drawing. Coordinates are native Graphics coords (origin
   bottom-left, y up) — the same space maze.ml generates in and mouse_pos
   reports in, so nothing ever flips.

   Shape rules from the handoff: everything rounded (rect + 4 corner
   circles), outlines are a larger shape underneath the fill (Graphics has
   no stroke), buttons are pills, motion is stepped (no easing). *)

let paper = Theme.to_color Theme.paper
let paper_dim = Theme.to_color Theme.paper_dim
let wall_fill = Theme.to_color Theme.wall_fill
let ink = Theme.to_color Theme.ink
let ink_soft = Theme.to_color Theme.ink_soft
let poppy = Theme.to_color Theme.poppy
let void = Theme.to_color Theme.void

let char_color i = Theme.to_color (Theme.character i).color
let char_tint50 i = Theme.to_color (Theme.tint50 (Theme.character i).color)
let char_tint75 i = Theme.to_color (Theme.tint75 (Theme.character i).color)

(* ---- primitives ------------------------------------------------------------ *)

let fill_round_rect color x y w h r =
  let r = min r (min (w / 2) (h / 2)) in
  Graphics.set_color color;
  Graphics.fill_rect (x + r) y (w - (2 * r)) h;
  Graphics.fill_rect x (y + r) w (h - (2 * r));
  List.iter
    (fun (cx, cy) -> Graphics.fill_circle cx cy r)
    [ (x + r, y + r); (x + w - r, y + r); (x + r, y + h - r); (x + w - r, y + h - r) ]

(* Outline = larger rounded rect underneath. *)
let outlined_round_rect ~fill ~outline ~t x y w h r =
  fill_round_rect outline (x - t) (y - t) (w + (2 * t)) (h + (2 * t)) (r + t);
  fill_round_rect fill x y w h r

let fill_circle color cx cy r =
  Graphics.set_color color;
  Graphics.fill_circle cx cy r

let dashed_circle color cx cy r =
  Graphics.set_color color;
  let segs = 16 in
  for i = 0 to segs - 1 do
    if i mod 2 = 0 then begin
      let a0 = 360 * i / segs and a1 = 360 * (i + 1) / segs in
      Graphics.set_line_width 2;
      Graphics.draw_arc cx cy r r a0 a1
    end
  done;
  Graphics.set_line_width 1

let fill_triangle color (x1, y1) (x2, y2) (x3, y3) =
  Graphics.set_color color;
  Graphics.fill_poly [| (x1, y1); (x2, y2); (x3, y3) |]

let fill_diamond color cx cy r =
  Graphics.set_color color;
  Graphics.fill_poly [| (cx, cy + r); (cx + r, cy); (cx, cy - r); (cx - r, cy) |]

(* 4px checker dither of paper/paper-dim: dims finished/dormant sections. *)
let checker_dither (r : Maze.rect) =
  Graphics.set_color paper_dim;
  let x0 = r.x / 4 and y0 = r.y / 4 in
  for gy = y0 to (r.y + r.h - 1) / 4 do
    for gx = x0 to (r.x + r.w - 1) / 4 do
      if (gx + gy) mod 2 = 0 then Graphics.fill_rect (gx * 4) (gy * 4) 4 4
    done
  done

(* ---- bitmap text ------------------------------------------------------------ *)

(* Draw [text] with bottom-left corner at (x, y). [shear] fakes the -3 degree
   slam rotation: each pixel row shifts horizontally as y rises. *)
let text ?(shear = 0.) color ~scale x y s =
  Graphics.set_color color;
  Font.iter_pixels s (fun ~i ~col ~row ->
      let py = y + ((Font.rows - 1 - row) * scale) in
      let dx = int_of_float (shear *. float_of_int (py - y)) in
      let px = x + (((i * Font.advance) + col) * scale) + dx in
      Graphics.fill_rect px py scale scale)

let text_centered ?shear color ~scale cx cy s =
  let w = Font.text_width ~scale s and h = Font.text_height ~scale in
  text ?shear color ~scale (cx - (w / 2)) (cy - (h / 2)) s

(* ---- widgets ----------------------------------------------------------------- *)

type button = { bx : int; by : int; bw : int; bh : int; blabel : string }

let button_hit b (mx, my) = mx >= b.bx && mx <= b.bx + b.bw && my >= b.by && my <= b.by + b.bh

type button_style = Primary | Secondary | Disabled

(* Buttons are pills: radius = height/2. Primary = ink fill + paper text;
   secondary = paper fill + ink outline; disabled = ink-soft on paper-dim. *)
let draw_button ?(scale = Theme.scale_label) style b =
  let r = b.bh / 2 in
  (match style with
  | Primary -> fill_round_rect ink b.bx b.by b.bw b.bh r
  | Secondary -> outlined_round_rect ~fill:paper ~outline:ink ~t:3 b.bx b.by b.bw b.bh r
  | Disabled -> outlined_round_rect ~fill:paper_dim ~outline:ink_soft ~t:3 b.bx b.by b.bw b.bh r);
  let fg = match style with Primary -> paper | Secondary -> ink | Disabled -> ink_soft in
  text_centered fg ~scale (b.bx + (b.bw / 2)) (b.by + (b.bh / 2)) b.blabel

let chip ?(fg = ink) ?(bg = paper) x y label =
  let scale = Theme.scale_label in
  let w = Font.text_width ~scale label + 24 and h = Font.text_height ~scale + 16 in
  outlined_round_rect ~fill:bg ~outline:ink ~t:2 x y w h (h / 2);
  text fg ~scale (x + 12) (y + 8) label;
  w

(* ---- mascots ------------------------------------------------------------------ *)

(* 24px mascot with 3px ink outline and the shared face (2 eyes + smile).
   [ghost] = finished player roaming: tint75, dashed outline, no face. *)
let mascot ?(size = 12) ?(ghost = false) ~chr cx cy =
  let c = Theme.character chr in
  let color = if ghost then char_tint75 chr else char_color chr in
  let outline = if ghost then ink_soft else ink in
  let s = size in
  (match c.shape with
  | Theme.Circle ->
    if not ghost then fill_circle outline cx cy (s + 3);
    fill_circle color cx cy s
  | Theme.RoundSquare ->
    if not ghost then fill_round_rect outline (cx - s - 3) (cy - s - 3) ((2 * s) + 6) ((2 * s) + 6) 8;
    fill_round_rect color (cx - s) (cy - s) (2 * s) (2 * s) 6
  | Theme.Triangle ->
    if not ghost then
      fill_triangle outline (cx, cy + s + 4) (cx - s - 4, cy - s - 3) (cx + s + 4, cy - s - 3);
    fill_triangle color (cx, cy + s) (cx - s, cy - s) (cx + s, cy - s)
  | Theme.Diamond ->
    if not ghost then fill_diamond outline cx cy (s + 4);
    fill_diamond color cx cy s);
  if ghost then dashed_circle ink_soft cx cy (s + 2)
  else begin
    (* face: 2 ink dot eyes + small arc smile *)
    Graphics.set_color ink;
    Graphics.fill_circle (cx - 4) (cy + 2) 2;
    Graphics.fill_circle (cx + 4) (cy + 2) 2;
    Graphics.set_line_width 2;
    Graphics.draw_arc cx (cy - 1) 4 3 200 340;
    Graphics.set_line_width 1
  end

(* ---- maze -------------------------------------------------------------------- *)

let draw_maze_base (m : Maze.t) ~dim_sections =
  (* dormant/finished sections get the checker dither over paper *)
  Array.iter
    (fun (s : Maze.section) -> if dim_sections.(s.player) then checker_dither s.bounds)
    m.sections;
  Array.iter (fun (r : Maze.rect) -> Graphics.set_color ink; Graphics.fill_rect r.x r.y r.w r.h) m.dividers;
  Array.iter
    (fun (r : Maze.rect) ->
      outlined_round_rect ~fill:wall_fill ~outline:ink ~t:2 r.x r.y r.w r.h Maze.corner_radius)
    m.walls

let draw_pads (m : Maze.t) ~finished =
  Array.iter
    (fun (s : Maze.section) ->
      let sx, sy = s.spawn and gx, gy = s.goal in
      (* spawn pad: dashed circle in owner color *)
      dashed_circle (char_color s.player) (int_of_float sx) (int_of_float sy)
        (int_of_float Maze.spawn_safe_radius);
      (* goal pad: filled circle in owner color, owner shape punched out in paper *)
      let cx = int_of_float gx and cy = int_of_float gy in
      let color = if finished.(s.player) then char_tint50 s.player else char_color s.player in
      fill_circle color cx cy (int_of_float Maze.goal_radius);
      let c = Theme.character s.player in
      (match c.shape with
      | Theme.Circle -> fill_circle paper cx cy 12
      | Theme.RoundSquare -> fill_round_rect paper (cx - 11) (cy - 11) 22 22 6
      | Theme.Triangle -> fill_triangle paper (cx, cy + 12) (cx - 12, cy - 10) (cx + 12, cy - 10)
      | Theme.Diamond -> fill_diamond paper cx cy 13))
    m.sections

(* Gate: 12px dashed bar in the OPENER's color; dashes scroll 12px / 0.9s.
   While opening (within the fade window) we step through tints; open gates
   rest at tint75. *)
let draw_gates (m : Maze.t) ~gate_open ~opened_at ~now =
  Array.iter
    (fun (g : Maze.gate) ->
      let r = g.grect in
      let base = char_color g.opener in
      let color =
        if not gate_open.(g.gid) then base
        else begin
          let dt = now -. opened_at.(g.gid) in
          if dt < Game_state.gate_fade_duration /. 3. then base
          else if dt < Game_state.gate_fade_duration *. 2. /. 3. then char_tint50 g.opener
          else char_tint75 g.opener
        end
      in
      Graphics.set_color color;
      let phase = int_of_float (now /. 0.9 *. 12.) mod 24 in
      if g.horizontal then begin
        (* bar spans horizontally: 12px tall, dashes along x *)
        let y = r.y + ((r.h - 12) / 2) in
        let x = ref (r.x - 24 + phase) in
        while !x < r.x + r.w do
          let x0 = max r.x !x and x1 = min (r.x + r.w) (!x + 12) in
          if x1 > x0 then Graphics.fill_rect x0 y (x1 - x0) 12;
          x := !x + 24
        done
      end
      else begin
        let x = r.x + ((r.w - 12) / 2) in
        let y = ref (r.y - 24 + phase) in
        while !y < r.y + r.h do
          let y0 = max r.y !y and y1 = min (r.y + r.h) (!y + 12) in
          if y1 > y0 then Graphics.fill_rect x y0 12 (y1 - y0);
          y := !y + 24
        done
      end;
      (* tag *)
      let label =
        if gate_open.(g.gid) then "GATE OPEN!"
        else Printf.sprintf "WAITS FOR %s" (Theme.character g.opener).cname
      in
      let cx = r.x + (r.w / 2) and cy = r.y + (r.h / 2) + 22 in
      text_centered (if gate_open.(g.gid) then ink_soft else ink) ~scale:Theme.scale_small cx cy label)
    m.gates

(* Cursor with trail of 5 ghosts (tint50 -> tint75, 10 -> 4 px) + name tag
   16px above, hidden while moving > 500 px/s. *)
let draw_cursor ~chr ~ghost ~speed ~trail (x, y) =
  let cx = int_of_float x and cy = int_of_float y in
  List.iteri
    (fun i (tx, ty) ->
      let r = max 4 (10 - (i * 2)) in
      let col = if i < 2 then char_tint50 chr else char_tint75 chr in
      fill_circle col (int_of_float tx) (int_of_float ty) r)
    trail;
  mascot ~ghost ~chr cx cy;
  (* faint dashed hitbox circle, per the handoff *)
  if not ghost then dashed_circle ink_soft cx cy (int_of_float Physics.hitbox_radius);
  if (not ghost) && speed <= Game_state.nametag_hide_speed then
    text_centered (char_color chr) ~scale:2 cx (cy + 16 + 8) (Theme.character chr).cname

(* Cheer ping: paper ripple. [age] in [0, 0.5). *)
let draw_ping (x, y) ~age =
  Graphics.set_color paper;
  Graphics.set_line_width 3;
  let r = 8 + int_of_float (age *. 80.) in
  Graphics.draw_circle (int_of_float x) (int_of_float y) r;
  Graphics.set_color ink_soft;
  Graphics.draw_circle (int_of_float x) (int_of_float y) (max 1 (r - 6));
  Graphics.set_line_width 1

(* ---- HUD ---------------------------------------------------------------------- *)

let hud_y = Theme.screen_h - Theme.hud_h

let draw_hud ~room_code ~players ~statuses ~elapsed =
  Graphics.set_color paper_dim;
  Graphics.fill_rect 0 hud_y Theme.screen_w Theme.hud_h;
  Graphics.set_color ink;
  Graphics.fill_rect 0 hud_y Theme.screen_w 3;
  ignore (chip 16 (hud_y + 20) room_code);
  let x = ref 190 in
  List.iter
    (fun (chr, status) ->
      let c = Theme.character chr in
      let label = Printf.sprintf "%s %s" c.cname status in
      let scale = Theme.scale_small in
      let w = Font.text_width ~scale label + 40 in
      outlined_round_rect ~fill:paper ~outline:ink ~t:2 !x (hud_y + 22) w 36 18;
      mascot ~size:8 ~chr (!x + 18) (hud_y + 40);
      text ink ~scale (!x + 32) (hud_y + 32) label;
      x := !x + w + 10)
    (List.combine players statuses);
  text_centered ink ~scale:Theme.scale_title (Theme.screen_w - 120) (hud_y + 40)
    (Game_state.fmt_time elapsed)

(* ---- screens ------------------------------------------------------------------- *)

let clear ?(color = paper) () =
  Graphics.set_color color;
  Graphics.fill_rect 0 0 Theme.screen_w Theme.screen_h

let cx = Theme.screen_w / 2

(* S0 Title *)
let title_host_btn = { bx = cx - 340; by = 280; bw = 300; bh = 72; blabel = "HOST MAZE" }
let title_join_btn = { bx = cx + 40; by = 280; bw = 300; bh = 72; blabel = "JOIN" }
let title_name_field = { bx = cx - 340; by = 200; bw = 300; bh = 48; blabel = "" }
let title_code_field = { bx = cx + 40; by = 200; bw = 300; bh = 48; blabel = "" }

let draw_title ~name ~code ~focus_code ~status =
  clear ();
  text_centered ~shear:0.05 ink ~scale:Theme.scale_slam cx 600 "STEADY!";
  text_centered ink_soft ~scale:Theme.scale_small cx 520 "A CO-OP MAZE ABOUT NOT TOUCHING THINGS";
  draw_button Primary title_host_btn;
  draw_button Secondary title_join_btn;
  (* join code field sits under the JOIN button *)
  let f = title_code_field in
  outlined_round_rect
    ~fill:paper ~outline:(if focus_code then ink else ink_soft) ~t:2 f.bx f.by f.bw f.bh 12;
  let code_disp = if code = "" then "KIWI-__" else code in
  text_centered (if code = "" then ink_soft else ink) ~scale:Theme.scale_label
    (f.bx + (f.bw / 2)) (f.by + (f.bh / 2)) code_disp;
  let nf = title_name_field in
  outlined_round_rect
    ~fill:paper ~outline:(if focus_code then ink_soft else ink) ~t:2 nf.bx nf.by nf.bw nf.bh 12;
  text_centered ink ~scale:Theme.scale_label (nf.bx + (nf.bw / 2)) (nf.by + (nf.bh / 2))
    (if name = "" then "TYPE A NICKNAME" else name);
  text_centered ink_soft ~scale:Theme.scale_small cx 140
    "CLICK A FIELD, TYPE TO EDIT. TAB SWITCHES. MAX 8 CHARS.";
  text_centered ink_soft ~scale:Theme.scale_small cx 60 status

(* S1 Lobby *)
let lobby_card i =
  let w = 240 and h = 320 in
  let gap = 40 in
  let total = (4 * w) + (3 * gap) in
  { bx = cx - (total / 2) + (i * (w + gap)); by = 260; bw = w; bh = h; blabel = "" }

let lobby_prank_btn = { bx = 40; by = 40; bw = 260; bh = 60; blabel = "PRANK SETUP" }
let lobby_ready_btn = { bx = 340; by = 40; bw = 200; bh = 60; blabel = "READY" }
let lobby_start_btn = { bx = Theme.screen_w - 320; by = 40; bw = 280; bh = 60; blabel = "START MAZE" }
let lobby_copy_btn = { bx = 320; by = Theme.screen_h - 64; bw = 180; bh = 48; blabel = "COPY CODE" }

let draw_lobby ~room_code ~players ~me ~host ~any_no_video =
  clear ();
  ignore (chip 40 (Theme.screen_h - 64) room_code);
  draw_button ~scale:Theme.scale_small Secondary lobby_copy_btn;
  let joined = List.length players in
  text (if joined = 4 then poppy else ink) ~scale:Theme.scale_label (Theme.screen_w - 260)
    (Theme.screen_h - 52)
    (Printf.sprintf "%d/4 JOINED" joined);
  (* character cards *)
  for i = 0 to 3 do
    let card = lobby_card i in
    let owner = List.find_opt (fun (p : Protocol.player_info) -> p.chr = Some i) players in
    (match owner with
    | Some p ->
      outlined_round_rect ~fill:paper ~outline:(char_color i) ~t:3 card.bx card.by card.bw card.bh 20;
      mascot ~size:36 ~chr:i (card.bx + (card.bw / 2)) (card.by + card.bh - 100);
      text_centered (char_color i) ~scale:Theme.scale_label (card.bx + (card.bw / 2))
        (card.by + card.bh - 190) (Theme.character i).cname;
      text_centered ink ~scale:Theme.scale_small (card.bx + (card.bw / 2)) (card.by + 90) p.pname;
      let chip_label = if p.ready then "READY" else "PICKING..." in
      let chw = Font.text_width ~scale:Theme.scale_small chip_label + 24 in
      let chx = card.bx + ((card.bw - chw) / 2) in
      if p.ready then begin
        fill_round_rect (char_color i) chx (card.by + 30) chw 34 17;
        text (Theme.to_color Theme.paper) ~scale:Theme.scale_small (chx + 12) (card.by + 39) chip_label
      end
      else begin
        outlined_round_rect ~fill:paper ~outline:ink_soft ~t:2 chx (card.by + 30) chw 34 17;
        text ink_soft ~scale:Theme.scale_small (chx + 12) (card.by + 39) chip_label
      end;
      if Some p.pid = me then
        text_centered ink_soft ~scale:Theme.scale_small (card.bx + (card.bw / 2)) (card.by - 24) "YOU"
    | None ->
      (* open slot: dashed card *)
      fill_round_rect paper_dim card.bx card.by card.bw card.bh 20;
      Graphics.set_color ink_soft;
      Graphics.set_line_width 2;
      let dash = 12 in
      let step = ref 0 in
      let rim_x = ref card.bx in
      while !rim_x < card.bx + card.bw do
        if !step mod 2 = 0 then begin
          Graphics.moveto !rim_x card.by;
          Graphics.lineto (min (card.bx + card.bw) (!rim_x + dash)) card.by;
          Graphics.moveto !rim_x (card.by + card.bh);
          Graphics.lineto (min (card.bx + card.bw) (!rim_x + dash)) (card.by + card.bh)
        end;
        incr step;
        rim_x := !rim_x + dash
      done;
      let rim_y = ref card.by in
      step := 0;
      while !rim_y < card.by + card.bh do
        if !step mod 2 = 0 then begin
          Graphics.moveto card.bx !rim_y;
          Graphics.lineto card.bx (min (card.by + card.bh) (!rim_y + dash));
          Graphics.moveto (card.bx + card.bw) !rim_y;
          Graphics.lineto (card.bx + card.bw) (min (card.by + card.bh) (!rim_y + dash))
        end;
        incr step;
        rim_y := !rim_y + dash
      done;
      Graphics.set_line_width 1;
      mascot ~ghost:true ~size:30 ~chr:i (card.bx + (card.bw / 2)) (card.by + card.bh - 100);
      text_centered ink_soft ~scale:Theme.scale_small (card.bx + (card.bw / 2)) (card.by + 90)
        "OPEN SLOT";
      text_centered ink_soft ~scale:Theme.scale_small (card.bx + (card.bw / 2)) (card.by + 45)
        room_code)
  done;
  (* bottom bar *)
  draw_button Secondary lobby_prank_btn;
  if any_no_video then fill_circle poppy (lobby_prank_btn.bx + lobby_prank_btn.bw - 16) (lobby_prank_btn.by + lobby_prank_btn.bh - 12) 7;
  let my_ready =
    match List.find_opt (fun (p : Protocol.player_info) -> Some p.pid = me) players with
    | Some p -> p.ready
    | None -> false
  in
  draw_button (if my_ready then Primary else Secondary)
    { lobby_ready_btn with blabel = (if my_ready then "READY!" else "READY") };
  let all_ready = players <> [] && List.for_all (fun (p : Protocol.player_info) -> p.ready) players in
  let is_host = me = Some host in
  if is_host then draw_button (if all_ready then Primary else Disabled) lobby_start_btn
  else
    text_centered ink_soft ~scale:Theme.scale_small (lobby_start_btn.bx + (lobby_start_btn.bw / 2))
      (lobby_start_btn.by + 30) "HOST STARTS THE MAZE";
  text_centered ink_soft ~scale:Theme.scale_small cx 130
    "START UNLOCKS WHEN EVERYONE IS READY. SHARE THE CODE - MAZE SCALES TO 1-4."

(* S2 Prank setup *)
let prank_back_btn = { bx = 40; by = 40; bw = 180; bh = 60; blabel = "BACK" }
let prank_action_btn ~row = { bx = Theme.screen_w - 320; by = 560 - (row * 110); bw = 280; bh = 56; blabel = "" }

let draw_prank_setup ~players ~me ~path_input ~uploading_pct =
  clear ();
  text_centered ink ~scale:Theme.scale_title cx (Theme.screen_h - 60) "PRANK SETUP";
  text_centered ink_soft ~scale:Theme.scale_small cx (Theme.screen_h - 110)
    "ANYONE TOUCHES A WALL: EVERYONE WATCHES. CHOOSE WISELY.";
  List.iteri
    (fun row (p : Protocol.player_info) ->
      let y = 560 - (row * 110) in
      outlined_round_rect ~fill:paper ~outline:ink ~t:2 60 y (Theme.screen_w - 120) 80 16;
      (match p.chr with
      | Some chr -> mascot ~size:16 ~chr 110 (y + 40)
      | None -> ());
      text ink ~scale:Theme.scale_label 160 (y + 30) p.pname;
      let status =
        match p.vstatus with
        | Protocol.No_video -> "+ ADD A VIDEO (OR KEEP THE DEFAULT)"
        | Protocol.Uploading pct -> Printf.sprintf "UPLOADING... %d%%" pct
        | Protocol.Has_video f when Some p.pid = me -> Printf.sprintf "%s - SENT TO ALL" f
        | Protocol.Has_video _ -> "SENT TO ALL" (* others' files are never shown *)
        | Protocol.Default_video -> "DEFAULT - AIRHORN_BABY.MP4"
      in
      text ink_soft ~scale:Theme.scale_small 420 (y + 32) status;
      (match p.vstatus with
      | Protocol.Uploading pct ->
        outlined_round_rect ~fill:paper ~outline:ink_soft ~t:2 420 (y + 12) 300 10 5;
        fill_round_rect (char_color (Option.value p.chr ~default:0)) 420 (y + 12) (max 10 (300 * pct / 100)) 10 5
      | _ -> ());
      if Some p.pid = me then begin
        let b = prank_action_btn ~row in
        let label =
          match p.vstatus with Protocol.Has_video _ -> "REPLACE" | _ -> "UPLOAD YOURS"
        in
        draw_button ~scale:Theme.scale_small Secondary { b with blabel = label }
      end)
    players;
  (* file path input (Graphics has no file dialog) *)
  outlined_round_rect ~fill:paper ~outline:ink ~t:2 60 130 (Theme.screen_w - 120) 56 12;
  text (if path_input = "" then ink_soft else ink) ~scale:Theme.scale_small 84 148
    (if path_input = "" then "TYPE A VIDEO FILE PATH THEN PRESS ENTER" else path_input);
  (match uploading_pct with
  | Some pct -> text ink_soft ~scale:Theme.scale_small 84 100 (Printf.sprintf "SENDING... %d%%" pct)
  | None -> ());
  text_centered ink_soft ~scale:Theme.scale_small cx 60
    "MP4/WEBM. MAX 20MB / 30S. PLAYS FULLSCREEN TO EVERYONE (YES, YOU TOO)";
  draw_button ~scale:Theme.scale_small Secondary prank_back_btn

(* S5 Win *)
let win_back_btn = { bx = cx - 470; by = 100; bw = 300; bh = 72; blabel = "RUN IT BACK" }
let win_harder_btn = { bx = cx - 150; by = 100; bw = 300; bh = 72; blabel = "HARDER MAZE" }
let win_lobby_btn = { bx = cx + 170; by = 100; bw = 300; bh = 72; blabel = "LOBBY" }

let draw_win ~n ~time ~seed ~stats ~is_host ~confetti =
  clear ();
  List.iter
    (fun (x, y, chr, kind) ->
      if kind then fill_circle (char_color chr) (int_of_float x) (int_of_float y) 6
      else begin
        Graphics.set_color (char_color chr);
        Graphics.fill_rect (int_of_float x) (int_of_float y) 10 10
      end)
    confetti;
  text_centered ~shear:0.05 ink ~scale:Theme.scale_slam cx 560 "ESCAPED!!";
  text_centered ink_soft ~scale:Theme.scale_label cx 460
    (Printf.sprintf "ALL %d MADE IT. %s. MAZE #%Ld" n (Game_state.fmt_time time) seed);
  let x = ref (cx - (List.fold_left (fun a s -> a + Font.text_width ~scale:2 s + 34) 0 stats / 2)) in
  List.iter
    (fun s ->
      let w = chip ~fg:ink ~bg:paper_dim !x 320 s in
      x := !x + w + 10)
    stats;
  if is_host then begin
    draw_button Primary win_back_btn;
    draw_button Secondary win_harder_btn;
    draw_button Secondary win_lobby_btn
  end
  else text_centered ink_soft ~scale:Theme.scale_label cx 130 "WAITING FOR HOST..."

(* S6 beat 1: loss slam *)
let draw_loss_slam ~culprit ~shake =
  clear ~color:ink ();
  let ox, oy = shake in
  text_centered ~shear:(-0.06) paper ~scale:Theme.scale_slam (cx + ox) (450 + oy) "YOU LOST!!";
  let label = Printf.sprintf "%s TOUCHED A WALL" (Theme.character culprit).cname in
  let w = Font.text_width ~scale:Theme.scale_label label + 40 in
  fill_round_rect (char_color culprit) (cx - (w / 2) + ox) (300 + oy) w 50 25;
  text_centered paper ~scale:Theme.scale_label (cx + ox) (325 + oy) label

(* S6 beat 3: blame report *)
let blame_back_btn = { bx = cx - 320; by = 60; bw = 300; bh = 64; blabel = "RUN IT BACK" }
let blame_lobby_btn = { bx = cx + 20; by = 60; bw = 300; bh = 64; blabel = "LOBBY" }

type blame_row = { br_chr : int; br_name : string; br_line : string; br_culprit : bool }

let draw_blame ~rows ~quip ~is_host =
  clear ();
  text_centered ink ~scale:Theme.scale_title cx (Theme.screen_h - 80) "THE BLAME REPORT";
  List.iteri
    (fun i r ->
      let y = 560 - (i * 100) in
      let bg = if r.br_culprit then char_tint50 r.br_chr else paper in
      outlined_round_rect ~fill:bg ~outline:ink ~t:2 100 y (Theme.screen_w - 200) 80 16;
      mascot ~size:16 ~chr:r.br_chr 150 (y + 40);
      text ink ~scale:Theme.scale_label 200 (y + 30) r.br_name;
      text (if r.br_culprit then ink else ink_soft) ~scale:Theme.scale_small 520 (y + 32) r.br_line)
    rows;
  text_centered ink_soft ~scale:Theme.scale_small cx 170 quip;
  if is_host then begin
    draw_button Primary blame_back_btn;
    draw_button Secondary blame_lobby_btn
  end
  else text_centered ink_soft ~scale:Theme.scale_small cx 90 "WAITING FOR HOST..."

(* Countdown overlay: maze visible, input locked. *)
let draw_countdown_overlay label =
  text_centered ink ~scale:Theme.scale_title cx (Theme.screen_h / 2) label

(* Toast: one slot, bottom-center. error = poppy, info = paper. *)
let draw_toast ~error msg =
  let scale = Theme.scale_small in
  let w = Font.text_width ~scale msg + 48 in
  let x = cx - (w / 2) and y = 16 in
  outlined_round_rect ~fill:(if error then poppy else paper) ~outline:ink ~t:2 x y w 44 22;
  text (if error then paper else ink) ~scale (x + 24) (y + 15) msg

let draw_pause_overlay ~retry =
  Graphics.set_color paper_dim;
  Graphics.fill_rect 0 ((Theme.screen_h / 2) - 60) Theme.screen_w 120;
  Graphics.set_color ink;
  Graphics.fill_rect 0 ((Theme.screen_h / 2) - 63) Theme.screen_w 3;
  Graphics.fill_rect 0 ((Theme.screen_h / 2) + 60) Theme.screen_w 3;
  text_centered ink ~scale:Theme.scale_label cx (Theme.screen_h / 2)
    (Printf.sprintf "CONNECTION WOBBLY - MAZE FROZEN FOR EVERYONE. RETRY %d/5" retry)

let present () = Graphics.synchronize ()
