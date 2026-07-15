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

(* Room topology, rolled per seed for N>=2: Rooms = each player sealed in
   their own room (four quadrants at N=4), joined only through the gate
   dependency; Shared = one big labyrinth every player shares, with all their
   goals scattered inside it (ported from Knot Alone's single-room mazes).
   N=1 is always a single room. *)
type mode = Rooms | Shared

let mode_name = function Rooms -> "SEALED ROOMS" | Shared -> "OPEN LABYRINTH"

(* Short human-friendly maze number for HUD/win copy (full seed is an int64
   eyesore; this is display-only, the real seed still drives generation). *)
let short_id seed = Int64.to_int (Int64.rem (Int64.abs seed) 10_000L)

type t = {
  seed : int64;
  n : int;
  flavor : flavor;
  mode : mode;
  sections : section array;
  walls : rect array;    (* rounded islands + pinch nubs, radius 8, wall_fill *)
  dividers : rect array; (* solid ink margins between/around sections *)
  gates : gate array;
  pinches : rect array;  (* the narrowed gaps, for the danger highlight *)
}

let wall_thick = 16
let corner_radius = 8
let goal_radius = 32.
let spawn_safe_radius = 34.
let key_radius = 18.
let play_h = 720

(* A pinch narrows a corridor doorway down to this width: a real squeeze the
   smoothed cursor loves to overshoot, but the centred solution path still
   clears the hitbox (pinch_width/2 > Physics.hitbox_radius). *)
let pinch_width ~corridor = max 40 (corridor / 2)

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

(* A reachable cell OFF the solution path, mid-to-deep (40-100% of goal depth)
   so grabbing the key is a real detour; fallback = the path's midpoint. *)
let pick_key rng ~dist ~path ~goal_depth ~cols ~rows =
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
  let key_cell = pick_key rng ~dist ~path ~goal_depth ~cols ~rows in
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

(* (tx, ty): the wall-slot tile of the carved opening between two adjacent
   cells. In Shared mode every section shares one grid + origin, so this is a
   stable per-doorway key across the different players' routes. *)
let path_edge_tile (c1x, c1y) (c2x, c2y) = (c1x + c2x + 1, c1y + c2y + 1)

let tile_rect s (tx, ty) =
  let gx, gy = s.origin in
  let x = tile_px gx s.pitch tx and y = tile_px gy s.pitch ty in
  let w = tile_size ~corridor:s.corridor tx and h = tile_size ~corridor:s.corridor ty in
  { x; y; w; h }

(* Place a gate on [s]'s solution path at 55-70% of its depth: the gate fills
   the carved opening between two consecutive path cells. *)
let place_gate rng s ~gid ~opener =
  let path = Array.of_list s.path in
  let len = Array.length path in
  let lo = max 1 (len * 55 / 100) and hi = max 1 (min (len - 1) (len * 70 / 100)) in
  let k = if hi <= lo then lo else lo + Rng.int rng (hi - lo + 1) in
  let grect = tile_rect s (path_edge_tile path.(k - 1) path.(k)) in
  { gid; grect; horizontal = (grect.h = wall_thick); owner = s.player; opener }

(* Which passage does a gate block, in cell coords? Used for BFS validation.
   A gate is deadly (and blocking) only to its OWNER in both modes, so peers
   in a Shared labyrinth pass freely through someone else's locked gate --
   which also keeps the dependency DAG solvable on the shared tree. *)
let gate_blocks_edge s g (c1 : int * int) (c2 : int * int) =
  if g.owner <> s.player then false
  else
    let tx, ty = path_edge_tile c1 c2 in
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

(* ---- pinches -------------------------------------------------------------- *)

(* Narrow one doorway on [s]'s path into a pinch: two wall nubs flanking a
   [pinch_width]-wide gap. Returns the nub rects (folded into [walls], so
   collision & rendering pick them up for free) and the open gap rect. *)
let pinch_nubs s (c1, c2) =
  let r = tile_rect s (path_edge_tile c1 c2) in
  let pw = pinch_width ~corridor:s.corridor in
  if r.w = wall_thick then
    (* horizontal passage: opening is 16px wide, corridor tall -> pinch in y *)
    let side = (r.h - pw) / 2 in
    ( [ { r with h = side }; { r with y = r.y + r.h - side; h = side } ],
      { r with y = r.y + side; h = pw } )
  else
    (* vertical passage: opening is corridor wide, 16px tall -> pinch in x *)
    let side = (r.w - pw) / 2 in
    ( [ { r with w = side }; { r with x = r.x + r.w - side; w = side } ],
      { r with x = r.x + side; w = pw } )

(* One pinch per route, 30-50% deep (clear of the gate band), deduped by gap
   position so a shared doorway is pinched only once. *)
let place_pinches rng sections =
  let seen = Hashtbl.create 16 in
  let nubs = ref [] and gaps = ref [] in
  Array.iter
    (fun s ->
      let path = Array.of_list s.path in
      let len = Array.length path in
      if len >= 4 then begin
        let lo = max 1 (len * 30 / 100) and hi = max 1 (min (len - 1) (len * 50 / 100)) in
        let k = if hi <= lo then lo else lo + Rng.int rng (hi - lo + 1) in
        let ns, gap = pinch_nubs s (path.(k - 1), path.(k)) in
        let key = (gap.x, gap.y) in
        if not (Hashtbl.mem seen key) then begin
          Hashtbl.replace seen key ();
          nubs := ns @ !nubs;
          gaps := gap :: !gaps
        end
      end)
    sections;
  (Array.of_list !nubs, Array.of_list !gaps)

(* ---- mode generators ------------------------------------------------------ *)

let gate_chain rng sections ~n =
  if n = 1 then [||]
  else begin
    let perm = Array.init n (fun i -> i) in
    Rng.shuffle rng perm;
    (* perm.(0) is the OPENER: no gate. Chain: perm.(i-1) opens perm.(i). *)
    Array.init (n - 1) (fun i ->
        place_gate rng sections.(perm.(i + 1)) ~gid:i ~opener:perm.(i))
  end

(* Roll A: one room per player, tiled by [layout] (four quadrants at N=4). *)
let gen_rooms rng ~flavor ~n =
  let bounds, pitch, corridor = layout n in
  let path_range = if n = 1 then (22, 30) else (16, 22) in
  let sections =
    Array.of_list
      (List.mapi
         (fun player b ->
           gen_section_tuned rng ~flavor ~player ~bounds:b ~pitch ~corridor ~path_range)
         bounds)
  in
  (sections, gate_chain rng sections ~n)

(* n deep, well-separated goal cells for the shared labyrinth: the deepest
   cells (BFS from the common spawn) that stay a separation apart, so routes
   diverge and their gates can land on distinct doorways. *)
let choose_shared_goals ~dist ~cols ~rows ~spawn ~n =
  let man (ax, ay) (bx, by) = abs (ax - bx) + abs (ay - by) in
  let cells = ref [] in
  for cy = 0 to rows - 1 do
    for cx = 0 to cols - 1 do
      if dist.(cy).(cx) > 0 then cells := (cx, cy) :: !cells
    done
  done;
  let arr = Array.of_list !cells in
  Array.sort
    (fun a b ->
      let da = dist.(snd a).(fst a) and db = dist.(snd b).(fst b) in
      if da <> db then compare db da else compare a b)
    arr;
  let rec pick sep =
    let chosen = ref [] in
    Array.iter
      (fun c ->
        if List.length !chosen < n && man c spawn >= sep
           && List.for_all (fun o -> man c o >= sep) !chosen
        then chosen := c :: !chosen)
      arr;
    if List.length !chosen >= n || sep <= 1 then Array.of_list (List.rev !chosen)
    else pick (sep - 1)
  in
  pick 3

(* Roll B: one big shared maze, everyone spawns at a common cell and each
   player owns a distinct goal scattered deep inside it. *)
let gen_shared rng ~flavor ~n =
  let bounds = { x = 0; y = 0; w = 1280; h = play_h } in
  let pitch = 88 and corridor = 72 in
  let cols = max 2 ((bounds.w - wall_thick) / pitch) in
  let rows = max 2 ((bounds.h - wall_thick) / pitch) in
  let gw = grid_px_size ~pitch cols and gh = grid_px_size ~pitch rows in
  let origin = (bounds.x + ((bounds.w - gw) / 2), bounds.y + ((bounds.h - gh) / 2)) in
  let grid = carve rng ~flavor ~cols ~rows in
  let spawn_cell = (cols / 2, 0) in
  let dist, parent = bfs grid ~cols ~rows spawn_cell in
  let goals = choose_shared_goals ~dist ~cols ~rows ~spawn:spawn_cell ~n in
  let templ =
    { player = 0; bounds; origin; cols; rows; pitch; corridor; grid;
      spawn = (0., 0.); goal = (0., 0.); key = (0., 0.); dist; goal_depth = 0; path = [] }
  in
  let spawn_px = cell_center templ spawn_cell in
  let sections =
    Array.init n (fun i ->
        let goal_cell = goals.(i) in
        let goal_depth = dist.(snd goal_cell).(fst goal_cell) in
        let path = path_to parent goal_cell in
        let key_cell = pick_key rng ~dist ~path ~goal_depth ~cols ~rows in
        { templ with
          player = i;
          spawn = spawn_px;
          goal = cell_center templ goal_cell;
          key = cell_center templ key_cell;
          goal_depth;
          path })
  in
  (sections, gate_chain rng sections ~n)

(* ---- top level ------------------------------------------------------------ *)

let generate ~seed ~n =
  if n < 1 || n > 4 then invalid_arg "Maze.generate: n must be 1..4";
  let rec attempt round =
    let rng = Rng.create (Int64.add seed (Int64.of_int (round * 1_000_003))) in
    let flavor = match Rng.int rng 3 with 0 -> Classic | 1 -> Halls | _ -> Twisty in
    let shared = n >= 2 && Rng.bool rng in
    let sections, gates =
      if shared then gen_shared rng ~flavor ~n else gen_rooms rng ~flavor ~n
    in
    if solvable sections gates || round >= 8 then (rng, flavor, shared, sections, gates)
    else attempt (round + 1)
  in
  let rng, flavor, shared, sections, gates = attempt 0 in
  let mode = if shared then Shared else Rooms in
  (* Shared mode: all sections share one grid, so draw its walls/margins once. *)
  let base = if shared then [| sections.(0) |] else sections in
  let islands = Array.to_list base |> List.concat_map islands_of_section in
  let dividers = Array.of_list (Array.to_list base |> List.concat_map dividers_of_section) in
  let nubs, pinches = place_pinches rng sections in
  let walls = Array.of_list (islands @ Array.to_list nubs) in
  { seed; n; flavor; mode; sections; walls; dividers; gates; pinches }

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
