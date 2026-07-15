(* Physics model invariants: determinism, convergence, speed cap, deadzone. *)

open Steady

let check name cond =
  if cond then Printf.printf "ok - %s\n" name
  else begin
    Printf.printf "FAIL - %s\n" name;
    exit 1
  end

let dist (x1, y1) (x2, y2) = sqrt (((x1 -. x2) ** 2.) +. ((y1 -. y2) ** 2.))

let () =
  (* deterministic: same inputs, same trajectory (server can replicate) *)
  let run () =
    let c = ref (Physics.at (100., 100.)) in
    for i = 1 to 120 do
      let mouse = (100. +. float_of_int (i * 3), 200.) in
      c := Physics.step !c ~mouse
    done;
    !c.pos
  in
  check "deterministic" (run () = run ());
  (* converges to a stationary mouse *)
  let c = ref (Physics.at (0., 0.)) in
  for _ = 1 to 300 do
    c := Physics.step !c ~mouse:(500., 400.)
  done;
  check "converges" (dist !c.pos (500., 400.) < 1.);
  (* speed cap: a huge jump can't move more than 1400px/s * dt per tick *)
  let c = Physics.at (0., 0.) in
  let c' = Physics.step c ~mouse:(10000., 0.) in
  let step_len = dist c'.pos c.pos in
  check "speed cap" (step_len <= (Physics.speed_cap *. Physics.tick_dt) +. 1e-9);
  check "speed cap is tight" (step_len >= (Physics.speed_cap *. Physics.tick_dt) -. 1e-6);
  (* deadzone: sub-0.4px wiggle doesn't move the cursor *)
  let c = Physics.at (10., 10.) in
  let c' = Physics.step c ~mouse:(10.2, 10.) in
  check "deadzone" (c'.pos = c.pos);
  (* prev tracks pos for sweeping *)
  let c = Physics.step (Physics.at (0., 0.)) ~mouse:(50., 0.) in
  check "prev tracked" (c.prev = (0., 0.));
  print_endline "test_physics: all passed"
