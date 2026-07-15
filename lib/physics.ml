(* Cursor smoothing per the design handoff — pure and deterministic so the
   server can replay it if needed. Fixed 60Hz tick with an accumulator owned
   by the caller; no wall-clock in the math.

     every tick: if |m - p| > deadzone then p += (m - p) * (1 - exp(-lambda*dt))
                 clamp |dp| <= speed_cap * dt
*)

type cursor = { pos : float * float; prev : float * float }

let tick_dt = 1. /. 60.
let lambda = 14. (* s^-1; tune 10-18 *)
let speed_cap = 1400. (* px/s *)
let deadzone = 0.4 (* px *)
let hitbox_radius = 12.
let spawn_grace = 1.2 (* seconds *)

let chase = 1. -. exp (-.lambda *. tick_dt) (* constant: dt is fixed *)

let at (x, y) = { pos = (x, y); prev = (x, y) }

let step c ~mouse:(mx, my) =
  let px, py = c.pos in
  let dx = mx -. px and dy = my -. py in
  let d = sqrt ((dx *. dx) +. (dy *. dy)) in
  if d <= deadzone then { c with prev = c.pos }
  else begin
    let sx = dx *. chase and sy = dy *. chase in
    let step_len = sqrt ((sx *. sx) +. (sy *. sy)) in
    let max_step = speed_cap *. tick_dt in
    let k = if step_len > max_step then max_step /. step_len else 1. in
    { pos = (px +. (sx *. k), py +. (sy *. k)); prev = c.pos }
  end

let speed c =
  let px, py = c.pos and qx, qy = c.prev in
  let dx = px -. qx and dy = py -. qy in
  sqrt ((dx *. dx) +. (dy *. dy)) /. tick_dt
