(* Collision tests against the physics cursor (circle r=12). Walls are
   rounded rects with radius 8: hit iff dist(point, rect inset by 8) < 8+12.
   Movement between ticks is swept in <=6px steps so fast cursors can't
   tunnel through a 16px wall. *)

let sweep_step = 6.

(* Distance from a point to an axis-aligned rect (0 inside). *)
let dist_to_rect (px, py) (r : Maze.rect) =
  let rx0 = float_of_int r.x and ry0 = float_of_int r.y in
  let rx1 = rx0 +. float_of_int r.w and ry1 = ry0 +. float_of_int r.h in
  let dx = Float.max 0. (Float.max (rx0 -. px) (px -. rx1)) in
  let dy = Float.max 0. (Float.max (ry0 -. py) (py -. ry1)) in
  sqrt ((dx *. dx) +. (dy *. dy))

let dist_to_round_rect p (r : Maze.rect) =
  let cr = Maze.corner_radius in
  let inset = { Maze.x = r.x + cr; y = r.y + cr; w = r.w - (2 * cr); h = r.h - (2 * cr) } in
  dist_to_rect p inset -. float_of_int cr

(* dist_to_round_rect is the distance to the rounded surface (<=0 inside),
   so "dist(cursor, inset_rect) < 8+12" from the spec is exactly "< 12". *)
let hits_wall_at maze p =
  Array.exists (fun r -> dist_to_round_rect p r < Physics.hitbox_radius) maze.Maze.walls
  || Array.exists (fun r -> dist_to_rect p r < Physics.hitbox_radius) maze.Maze.dividers

(* Locked-gate overlap: plain rect vs cursor circle. A gate is only deadly to
   its OWNER, so [~player] filters to that player's gates; omit it (as the
   tests do) to treat every gate as live. In Rooms mode this is a no-op (a
   player only ever reaches its own section); in Shared mode it lets peers
   walk through each other's locked gates. *)
let hits_gate_at ?player gates gate_open p =
  Array.exists
    (fun (g : Maze.gate) ->
      (match player with Some pl -> g.owner = pl | None -> true)
      && (not gate_open.(g.gid))
      && dist_to_rect p g.grect < Physics.hitbox_radius)
    gates

type hit = Wall | Gate

(* Sweep the segment prev->pos in <=6px steps; first hit wins. [~player] is
   forwarded to [hits_gate_at] so only that player's gates are lethal. *)
let sweep ?player maze ~gate_open ~prev:(x0, y0) ~pos:(x1, y1) =
  let dx = x1 -. x0 and dy = y1 -. y0 in
  let len = sqrt ((dx *. dx) +. (dy *. dy)) in
  let steps = max 1 (int_of_float (ceil (len /. sweep_step))) in
  let result = ref None in
  (try
     for i = 1 to steps do
       let t = float_of_int i /. float_of_int steps in
       let p = (x0 +. (dx *. t), y0 +. (dy *. t)) in
       if hits_wall_at maze p then begin
         result := Some (Wall, p);
         raise Exit
       end;
       if hits_gate_at ?player maze.Maze.gates gate_open p then begin
         result := Some (Gate, p);
         raise Exit
       end
     done
   with Exit -> ());
  !result

let at_goal (maze : Maze.t) ~player (px, py) =
  let gx, gy = maze.sections.(player).goal in
  let dx = px -. gx and dy = py -. gy in
  sqrt ((dx *. dx) +. (dy *. dy)) < Maze.goal_radius

let in_spawn_safe (maze : Maze.t) ~player (px, py) =
  let sx, sy = maze.sections.(player).spawn in
  let dx = px -. sx and dy = py -. sy in
  sqrt ((dx *. dx) +. (dy *. dy)) < Maze.spawn_safe_radius

(* Signed clearance in px between the cursor's edge and the nearest wall —
   the "clutch" stat: smallest clearance survived. *)
let clearance (maze : Maze.t) p =
  let walls = Array.fold_left (fun a r -> Float.min a (dist_to_round_rect p r)) infinity maze.Maze.walls in
  let divs = Array.fold_left (fun a r -> Float.min a (dist_to_rect p r)) infinity maze.Maze.dividers in
  Float.min walls divs -. Physics.hitbox_radius

let at_key (maze : Maze.t) ~player (px, py) =
  let kx, ky = maze.sections.(player).key in
  let dx = px -. kx and dy = py -. ky in
  sqrt ((dx *. dx) +. (dy *. dy)) < Maze.key_radius
