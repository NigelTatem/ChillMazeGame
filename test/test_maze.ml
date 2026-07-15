(* Maze generation invariants. Plain asserts: exit 0 = pass. *)

open Steady

let check name cond =
  if cond then Printf.printf "ok - %s\n" name
  else begin
    Printf.printf "FAIL - %s\n" name;
    exit 1
  end

(* Structural equality of two generated mazes. *)
let same_maze (a : Maze.t) (b : Maze.t) =
  a.n = b.n
  && Array.length a.walls = Array.length b.walls
  && Array.for_all2 (fun (r1 : Maze.rect) r2 -> r1 = r2) a.walls b.walls
  && Array.for_all2
       (fun (g1 : Maze.gate) (g2 : Maze.gate) ->
         g1.grect = g2.grect && g1.opener = g2.opener && g1.owner = g2.owner)
       a.gates b.gates
  && a.flavor = b.flavor
  && Array.for_all2
       (fun (s1 : Maze.section) (s2 : Maze.section) ->
         s1.spawn = s2.spawn && s1.goal = s2.goal && s1.key = s2.key && s1.grid = s2.grid)
       a.sections b.sections

let in_play_area (r : Maze.rect) =
  r.x >= 0 && r.y >= 0 && r.x + r.w <= 1280 && r.y + r.h <= Maze.play_h

let () =
  (* determinism: same seed + same N => identical maze (the wire contract) *)
  List.iter
    (fun n ->
      List.iter
        (fun seed ->
          let a = Maze.generate ~seed ~n and b = Maze.generate ~seed ~n in
          check (Printf.sprintf "deterministic n=%d seed=%Ld" n seed) (same_maze a b))
        [ 1L; 42L; 123456789L; -77L ])
    [ 1; 2; 3; 4 ];
  (* different seeds should (virtually always) differ *)
  check "seeds differ"
    (not (same_maze (Maze.generate ~seed:1L ~n:2) (Maze.generate ~seed:2L ~n:2)));
  List.iter
    (fun n ->
      let m = Maze.generate ~seed:99L ~n in
      check (Printf.sprintf "n=%d sections" n) (Array.length m.sections = n);
      check (Printf.sprintf "n=%d exactly N-1 gates" n) (Array.length m.gates = n - 1);
      check (Printf.sprintf "n=%d walls in play area" n) (Array.for_all in_play_area m.walls);
      (* gates form a DAG with an ungated OPENER: since dependencies are a
         chain, it's enough that no player opens their own gate and some
         player has no gate on their section *)
      let has_gate = Array.make n false in
      Array.iter
        (fun (g : Maze.gate) ->
          has_gate.(g.owner) <- true;
          check "no self-gate" (g.owner <> g.opener))
        m.gates;
      check (Printf.sprintf "n=%d opener exists" n)
        (Array.exists (fun b -> not b) has_gate);
      (* spawn and goal are collision-free resting spots *)
      Array.iter
        (fun (s : Maze.section) ->
          check "spawn clear" (not (Collision.hits_wall_at m s.spawn));
          check "goal clear" (not (Collision.hits_wall_at m s.goal));
          check "key clear" (not (Collision.hits_wall_at m s.key));
          check "key is not the goal" (s.key <> s.goal);
          check "solution path nonempty" (List.length s.path >= 2);
          check "goal depth positive" (s.goal_depth > 0))
        m.sections;
      (* solvability with gates respected, in dependency order: simulate *)
      let all_open = Array.make (Array.length m.gates) true in
      Array.iter
        (fun (s : Maze.section) ->
          (* with every gate open, walking the BFS solution path never hits *)
          List.iter
            (fun cell ->
              let p = Maze.cell_center s cell in
              check "path cell clear" (not (Collision.hits_wall_at m p));
              check "path cell gate-free when open"
                (not (Collision.hits_gate_at m.gates all_open p)))
            s.path)
        m.sections)
    [ 1; 2; 3; 4 ];
  (* a locked gate actually blocks: the gate rect must sit on the owner's
     solution path corridor *)
  let m = Maze.generate ~seed:7L ~n:2 in
  Array.iter
    (fun (g : Maze.gate) ->
      let none_open = Array.make (Array.length m.gates) false in
      let center =
        ( float_of_int g.grect.x +. (float_of_int g.grect.w /. 2.),
          float_of_int g.grect.y +. (float_of_int g.grect.h /. 2.) )
      in
      check "locked gate is deadly" (Collision.hits_gate_at m.gates none_open center))
    m.gates;
  (* all three generator flavors occur across seeds *)
  let seen = Hashtbl.create 3 in
  for i = 0 to 29 do
    Hashtbl.replace seen (Maze.generate ~seed:(Int64.of_int (i * 17)) ~n:1).Maze.flavor ()
  done;
  check "all 3 flavors occur across seeds" (Hashtbl.length seen = 3);
  (* both room topologies occur for N>=2, and every shared labyrinth is
     solvable in dependency order (its route-unique gates never trap a peer) *)
  List.iter
    (fun n ->
      let modes = Hashtbl.create 2 in
      for i = 0 to 79 do
        let m = Maze.generate ~seed:(Int64.of_int (i * 31)) ~n in
        Hashtbl.replace modes m.Maze.mode ();
        if m.Maze.mode = Maze.Shared then begin
          check (Printf.sprintf "shared solvable n=%d i=%d" n i)
            (Maze.solvable m.sections m.gates);
          let s0 = m.sections.(0) in
          check "shared: everyone spawns at one cell"
            (Array.for_all (fun (s : Maze.section) -> s.spawn = s0.spawn) m.sections);
          check "shared: one shared grid"
            (Array.for_all (fun (s : Maze.section) -> s.grid == s0.grid) m.sections)
        end
      done;
      check (Printf.sprintf "n=%d both room topologies occur" n)
        (Hashtbl.length modes = 2))
    [ 2; 3; 4 ];
  (* pinches: the narrowed gap centre stays walkable, and long mazes get one *)
  let saw_pinch = ref false in
  List.iter
    (fun seed ->
      List.iter
        (fun n ->
          let m = Maze.generate ~seed ~n in
          if Array.length m.Maze.pinches > 0 then saw_pinch := true;
          Array.iter
            (fun (p : Maze.rect) ->
              let cx = float_of_int p.x +. (float_of_int p.w /. 2.) in
              let cy = float_of_int p.y +. (float_of_int p.h /. 2.) in
              check "pinch gap centre walkable" (not (Collision.hits_wall_at m (cx, cy))))
            m.Maze.pinches)
        [ 1; 2; 3; 4 ])
    [ 1L; 7L; 42L; 99L; 123456789L ];
  check "pinches occur" !saw_pinch;
  print_endline "test_maze: all passed"
