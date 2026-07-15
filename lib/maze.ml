(* Deterministic maze generation per the STEADY! design handoff.

   Coordinates are Graphics-style: origin bottom-left, y up, pixels.
   Play area = 1280x720 (y in [0,720)); the HUD bar occupies y in [720,800).

   A section is one player's part of the maze: a coarse cell grid carved by a
   recursive backtracker, stored as a (2*cols+1) x (2*rows+1) tile grid where
   even tile indices are 16px wall lines and odd indices are corridor cells.
   Wall tiles are merged into rounded-rect "islands" (corner radius 8) which
   are both the visual and the collision shape. Sections are connected only
   logically (each player stays in their own section); N-1 corridors inside
   sections are gated: a gate opens when a specific other player finishes,
   and the dependency graph is a chain (a DAG, so no deadlocks) whose head —
   the OPENER — has no gate at all. Same seed + same N => identical maze. *)

type rect = { x : int; y : int; w : int; h : int }

type gate = {
  gid : int;
  grect : rect; (* full 16px wall slot the bar occupies; collision shape *)
  horizontal : bool; (* bar orientation: true = bar spans horizontally *)
  owner : int;  (* player whose section the gate is in *)
  opener : int; (* player whose FINISH opens it *)
}

type section = {
  player : int;
  bounds : rect;
  origin : int * int; (* px of the tile grid's bottom-left corner *)
  cols : int;
  rows : int;
  pitch : int;
  corridor : int;
  grid : bool array array; (* grid.(ty).(tx), true = wall *)
  spawn : float * float;   (* px center; safe radius 34 *)
  goal : float * float;    (* px center; pad radius 32 *)
  key : float * float;     (* px center of the key pickup; radius 18 *)
  dist : int array array;  (* BFS depth from spawn per cell, -1 unreachable *)
  goal_depth : int;
  path : (int * int) list; (* solution path, spawn cell -> goal cell *)
}

(* Generator flavors, chosen deterministically from the seed so every run
   feels a little different: Classic = uniform backtracker, Halls = bias
   toward continuing straight (long corridors), Twisty = bias toward turning
   (tight zigzags). Same skeleton, so solvability guarantees are unchanged. *)
type flavor = Classic | Halls | Twisty

let flavor_name = function
  | Classic -> "THE CLASSIC"
  | Halls -> "THE LONG HALLS"
  | Twisty -> "THE TWISTER"

(* Short human-friendly maze number for HUD/win copy (full seed is an int64
   eyesore; this is display-only, the real seed still drives generation). *)
let short_id seed = Int64.to_int (Int64.rem (Int64.abs seed) 10_000L)

type t = {
  seed : int64;
  n : int;
  flavor : flavor;
  sections : section array;
  walls : rect array;    (* rounded islands, radius 8, wall_fill *)
  dividers : rect array; (* solid ink margins between/around sections *)
  gates : gate array;
}

let wall_thick = 16
let corner_radius = 8
let goal_radius = 32.
let spawn_safe_radius = 34.
let key_radius = 18.
let play_h = 720

(* ---- tile-grid geometry -------------------------------------------------- *)

let tile_px origin_px pitch t = origin_px + (t / 2 * pitch) + (t mod 2 * wall_thick)
let tile_size ~corridor t = if t mod 2 = 0 then wall_thick else corridor
let grid_px_size ~pitch n_cells = (n_cells * pitch) + wall_thick

let cell_center s (cx, cy) =
  let gx, gy = s.origin in
  let x = tile_px gx s.pitch ((2 * cx) + 1) + (s.corridor / 2) in
  let y = tile_px gy s.pitch ((2 * cy) + 1) + (s.corridor / 2) in
  (float_of_int x, float_of_int y)

(* ---- generation ---------------------------------------------------------- *)

let carve rng ~flavor ~cols ~rows =
  let grid = Array.make_matrix ((2 * rows) + 1) ((2 * cols) + 1) true in
  let visited = Array.make_matrix rows cols false in
  let carve_cell (cx, cy) = grid.((2 * cy) + 1).((2 * cx) + 1) <- false in
  let carve_between (x1, y1) (x2, y2) = grid.(y1 + y2 + 1).(x1 + x2 + 1) <- false in
  (* stack entries carry the direction we entered the cell by, for bias *)
  let stack = Stack.create () in
  visited.(0).(0) <- true;
  carve_cell (0, 0);
  Stack.push ((0, 0), None) stack;
  while not (Stack.is_empty stack) do
    let (cx, cy), came = Stack.top stack in
    let dirs = [| (0, -1); (0, 1); (-1, 0); (1, 0) |] in
    Rng.shuffle rng dirs;
    let dirs =
      match (flavor, came) with
      | Halls, Some d when Rng.int rng 100 < 70 ->
        Array.of_list (d :: List.filter (fun x -> x <> d) (Array.to_list dirs))
      | Twisty, Some (dx, dy) when Rng.int rng 100 < 70 ->
        let perp (ax, ay) = (ax, ay) <> (dx, dy) && (ax, ay) <> (-dx, -dy) in
        let l = Array.to_list dirs in
        Array.of_list (List.filter perp l @ List.filter (fun d -> not (perp d)) l)
      | _ -> dirs
    in
    let next =
      Array.fold_left
        (fun acc (dx, dy) ->
          match acc with
          | Some _ -> acc
          | None ->
            let nx = cx + dx and ny = cy + dy in
            if nx >= 0 && nx < cols && ny >= 0 && ny < rows && not visited.(ny).(nx)
            then Some (nx, ny, (dx, dy))
            else None)
        None dirs
    in
    match next with
    | None -> ignore (Stack.pop stack)
    | Some (nx, ny, d) ->
      visited.(ny).(nx) <- true;
      carve_cell (nx, ny);
      carve_between (cx, cy) (nx, ny);
      Stack.push ((nx, ny), Some d) stack
  done;
  grid

(* BFS over cells from [src]; [blocked] can veto an edge (used for gates). *)
let bfs ?blocked grid ~cols ~rows src =
  let dist = Array.make_matrix rows cols (-1) in
  let parent = Hashtbl.create 64 in
  let q = Queue.create () in
  let sx, sy = src in
  dist.(sy).(sx) <- 0;
  Queue.push src q;
  while not (Queue.is_empty q) do
    let cx, cy = Queue.pop q in
    List.iter
      (fun (dx, dy) ->
        let nx = cx + dx and ny = cy + dy in
        if nx >= 0 && nx < cols && ny >= 0 && ny < rows && dist.(ny).(nx) < 0 then begin
          let open_passage = not grid.(cy + ny + 1).(cx + nx + 1) in
          let vetoed =
            match blocked with
            | Some f -> f (cx, cy) (nx, ny)
            | None -> false
          in
          if open_passage && not vetoed then begin
            dist.(ny).(nx) <- dist.(cy).(cx) + 1;
            Hashtbl.replace parent (nx, ny) (cx, cy);
            Queue.push (nx, ny) q
          end
        end)
      [ (0, -1); (0, 1); (-1, 0); (1, 0) ]
  done;
  (dist, parent)

let path_to parent dst =
  let rec go acc c =
    match Hashtbl.find_opt parent c with None -> c :: acc | Some p -> go (c :: acc) p
  in
  go [] dst

(* Per-N layout: section bounds, pitch, corridor. *)
let layout n =
  let pitch, corridor = if n = 4 then (88, 72) else (104, 88) in
  let bounds =
    match n with
    | 1 -> [ { x = 0; y = 0; w = 1280; h = play_h } ]
    | 2 ->
      [ { x = 0; y = 0; w = 640; h = play_h }; { x = 640; y = 0; w = 640; h = play_h } ]
    | 3 ->
      [ { x = 0; y = 0; w = 427; h = play_h };
        { x = 427; y = 0; w = 427; h = play_h };
        { x = 854; y = 0; w = 426; h = play_h } ]
    | 4 ->
      [ { x = 0; y = 0; w = 640; h = 360 };
        { x = 640; y = 0; w = 640; h = 360 };
        { x = 0; y = 360; w = 640; h = 360 };
        { x = 640; y = 360; w = 640; h = 360 } ]
    | _ -> invalid_arg "Maze.layout: n must be 1..4"
  in
  (bounds, pitch, corridor)

let gen_section rng ~flavor ~player ~bounds ~pitch ~corridor =
  let cols = max 2 ((bounds.w - wall_thick) / pitch) in
  let rows = max 2 ((bounds.h - wall_thick) / pitch) in
  let gw = grid_px_size ~pitch cols and gh = grid_px_size ~pitch rows in
  let origin = (bounds.x + ((bounds.w - gw) / 2), bounds.y + ((bounds.h - gh) / 2)) in
  let grid = carve rng ~flavor ~cols ~rows in
  (* spawn = random bottom-band cell; goal = farthest top-band cell by BFS. *)
  let spawn_cell = (Rng.int rng cols, 0) in
  let dist, parent = bfs grid ~cols ~rows spawn_cell in
  let goal_cell =
    let best = ref (0, -1) in
    for cx = 0 to cols - 1 do
      let d = dist.(rows - 1).(cx) in
      if d > snd !best then best := (cx, d)
    done;
    (fst !best, rows - 1)
  in
  let goal_depth = dist.(snd goal_cell).(fst goal_cell) in
  let path = path_to parent goal_cell in
  (* key pickup: a reachable cell OFF the solution path, mid-to-deep (40-100%
     of goal depth) so it's a real detour; fallback = the path's midpoint. *)
  let key_cell =
    let on_path = Hashtbl.create 32 in
    List.iter (fun c -> Hashtbl.replace on_path c ()) path;
    let lo = max 2 (goal_depth * 2 / 5) in
    let cands = ref [] in
    for cy = 0 to rows - 1 do
      for cx = 0 to cols - 1 do
        let d = dist.(cy).(cx) in
        if d >= lo && d <= goal_depth && not (Hashtbl.mem on_path (cx, cy)) then
          cands := (cx, cy) :: !cands
      done
    done;
    match !cands with
    | [] -> List.nth path (List.length path / 2)
    | l ->
      let arr = Array.of_list (List.rev l) in
      arr.(Rng.int rng (Array.length arr))
  in
  let s =
    { player; bounds; origin; cols; rows; pitch; corridor; grid;
      spawn = (0., 0.); goal = (0., 0.); key = (0., 0.); dist; goal_depth; path }
  in
  { s with
    spawn = cell_center s spawn_cell;
    goal = cell_center s goal_cell;
    key = cell_center s key_cell }

(* Regenerate up to 8 times aiming for the spec'd solution-path length,
   keeping the attempt whose path length is closest to the target range. *)
let gen_section_tuned rng ~flavor ~player ~bounds ~pitch ~corridor ~path_range:(lo, hi) =
  let badness s =
    let len = s.goal_depth in
    if len >= lo && len <= hi then 0 else min (abs (len - lo)) (abs (len - hi))
  in
  let rec go best attempts =
    if attempts >= 8 || badness best = 0 then best
    else
      let cand = gen_section rng ~flavor ~player ~bounds ~pitch ~corridor in
      go (if badness cand < badness best then cand else best) (attempts + 1)
  in
  go (gen_section rng ~flavor ~player ~bounds ~pitch ~corridor) 1

(* ---- wall islands (greedy rectangle merge over wall tiles) --------------- *)

let islands_of_section s =
  let th = (2 * s.rows) + 1 and tw = (2 * s.cols) + 1 in
  let claimed = Array.make_matrix th tw false in
  let gx, gy = s.origin in
  let out = ref [] in
  for ty = 0 to th - 1 do
    for tx = 0 to tw - 1 do
      if s.grid.(ty).(tx) && not claimed.(ty).(tx) then begin
        (* extend right *)
        let tx1 = ref tx in
        while !tx1 + 1 < tw && s.grid.(ty).(!tx1 + 1) && not claimed.(ty).(!tx1 + 1) do
          incr tx1
        done;
        (* extend up while the whole run is wall and unclaimed *)
        let ty1 = ref ty in
        let row_ok r =
          let ok = ref (r < th) in
          if !ok then
            for x = tx to !tx1 do
              if not s.grid.(r).(x) || claimed.(r).(x) then ok := false
            done;
          !ok
        in
        while row_ok (!ty1 + 1) do
          incr ty1
        done;
        for r = ty to !ty1 do
          for x = tx to !tx1 do
            claimed.(r).(x) <- true
          done
        done;
        let x0 = tile_px gx s.pitch tx and y0 = tile_px gy s.pitch ty in
        let x1 = tile_px gx s.pitch !tx1 + tile_size ~corridor:s.corridor !tx1 in
        let y1 = tile_px gy s.pitch !ty1 + tile_size ~corridor:s.corridor !ty1 in
        out := { x = x0; y = y0; w = x1 - x0; h = y1 - y0 } :: !out
      end
    done
  done;
  !out

(* Solid ink strips covering each section's margin around its tile grid; the
   union across sections forms the outer frame and inter-section dividers. *)
let dividers_of_section s =
  let gx, gy = s.origin in
  let gw = grid_px_size ~pitch:s.pitch s.cols and gh = grid_px_size ~pitch:s.pitch s.rows in
  let b = s.bounds in
  let strips =
    [ { x = b.x; y = b.y; w = b.w; h = gy - b.y }; (* below *)
      { x = b.x; y = gy + gh; w = b.w; h = b.y + b.h - (gy + gh) }; (* above *)
      { x = b.x; y = gy; w = gx - b.x; h = gh }; (* left *)
      { x = gx + gw; y = gy; w = b.x + b.w - (gx + gw); h = gh } (* right *) ]
  in
  List.filter (fun r -> r.w > 0 && r.h > 0) strips

(* ---- gates ---------------------------------------------------------------- *)

(* Place a gate on [s]'s solution path at 55-70% of its depth: the gate fills
   the carved opening between two consecutive path cells. *)
let place_gate rng s ~gid ~opener =
  let path = Array.of_list s.path in
  let len = Array.length path in
  let lo = max 1 (len * 55 / 100) and hi = max 1 (min (len - 1) (len * 70 / 100)) in
  let k = if hi <= lo then lo else lo + Rng.int rng (hi - lo + 1) in
  let (c1x, c1y) = path.(k - 1) and (c2x, c2y) = path.(k) in
  let tx = c1x + c2x + 1 and ty = c1y + c2y + 1 in
  let gx, gy = s.origin in
  let x = tile_px gx s.pitch tx and y = tile_px gy s.pitch ty in
  let w = tile_size ~corridor:s.corridor tx and h = tile_size ~corridor:s.corridor ty in
  { gid; grect = { x; y; w; h }; horizontal = (h = wall_thick); owner = s.player; opener }

(* Which passage does a gate block, in cell coords? Used for BFS validation. *)
let gate_blocks_edge s g (c1 : int * int) (c2 : int * int) =
  if g.owner <> s.player then false
  else
    let (x1, y1) = c1 and (x2, y2) = c2 in
    let tx = x1 + x2 + 1 and ty = y1 + y2 + 1 in
    let gx, gy = s.origin in
    tile_px gx s.pitch tx = g.grect.x && tile_px gy s.pitch ty = g.grect.y

(* ---- top level ------------------------------------------------------------ *)

let solvable sections gates =
  (* Simulate: repeatedly find a player whose spawn->goal BFS succeeds with
     currently-locked gates blocked; mark finished, open their gates. *)
  let n = Array.length sections in
  let finished = Array.make n false in
  let opened g = finished.(g.opener) in
  let can_finish s =
    let blocked c1 c2 =
      Array.exists (fun g -> (not (opened g)) && gate_blocks_edge s g c1 c2) gates
    in
    let spawn_cell =
      (* recover spawn cell from px center *)
      let gx, gy = s.origin in
      let sx = (int_of_float (fst s.spawn) - gx - wall_thick) / s.pitch in
      let sy = (int_of_float (snd s.spawn) - gy - wall_thick) / s.pitch in
      (sx, sy)
    in
    let dist, _ = bfs ~blocked s.grid ~cols:s.cols ~rows:s.rows spawn_cell in
    let goal_cell =
      let gx, gy = s.origin in
      let cx = (int_of_float (fst s.goal) - gx - wall_thick) / s.pitch in
      let cy = (int_of_float (snd s.goal) - gy - wall_thick) / s.pitch in
      (cx, cy)
    in
    dist.(snd goal_cell).(fst goal_cell) >= 0
  in
  let progress = ref true in
  while !progress do
    progress := false;
    Array.iter
      (fun s ->
        if (not finished.(s.player)) && can_finish s then begin
          finished.(s.player) <- true;
          progress := true
        end)
      sections
  done;
  Array.for_all (fun f -> f) finished

let generate ~seed ~n =
  if n < 1 || n > 4 then invalid_arg "Maze.generate: n must be 1..4";
  let rec attempt round =
    let rng = Rng.create (Int64.add seed (Int64.of_int (round * 1_000_003))) in
    let flavor = match Rng.int rng 3 with 0 -> Classic | 1 -> Halls | _ -> Twisty in
    let bounds, pitch, corridor = layout n in
    let path_range = if n = 1 then (22, 30) else (16, 22) in
    let sections =
      Array.of_list
        (List.mapi
           (fun player b ->
             gen_section_tuned rng ~flavor ~player ~bounds:b ~pitch ~corridor ~path_range)
           bounds)
    in
    let gates =
      if n = 1 then [||]
      else begin
        let perm = Array.init n (fun i -> i) in
        Rng.shuffle rng perm;
        (* perm.(0) is the OPENER: no gate. Chain: perm.(i-1) opens perm.(i). *)
        Array.init (n - 1) (fun i ->
            place_gate rng sections.(perm.(i + 1)) ~gid:i ~opener:perm.(i))
      end
    in
    if solvable sections gates || round >= 8 then (flavor, sections, gates)
    else attempt (round + 1)
  in
  let flavor, sections, gates = attempt 0 in
  let walls = Array.of_list (Array.to_list sections |> List.concat_map islands_of_section) in
  let dividers =
    Array.of_list (Array.to_list sections |> List.concat_map dividers_of_section)
  in
  { seed; n; flavor; sections; walls; dividers; gates }

(* Percent of the section cleared, for the blame report: BFS depth of the
   cell under [pos] relative to the goal depth. *)
let progress_pct t ~player (px, py) =
  let s = t.sections.(player) in
  let gx, gy = s.origin in
  let cx = (int_of_float px - gx - wall_thick) / s.pitch in
  let cy = (int_of_float py - gy - wall_thick) / s.pitch in
  if cx < 0 || cy < 0 || cx >= s.cols || cy >= s.rows || s.goal_depth <= 0 then 0
  else
    let d = s.dist.(cy).(cx) in
    if d < 0 then 0 else min 100 (d * 100 / s.goal_depth)
