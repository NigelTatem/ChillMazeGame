open! Core
open Knot_maze

let render grid =
  let width = Grid.width grid in
  let height = Grid.height grid in
  let start = Grid.start grid in
  let horizontal_edge ~y =
    List.init width ~f:(fun x ->
      match y = height - 1 || Grid.has_door grid { x; y } South with
      | true when y < height - 1 -> "   +"
      | true | false -> "---+")
    |> String.concat
  in
  let cell_row ~y =
    List.init width ~f:(fun x ->
      let body =
        match Grid.Cell.equal { x; y } start with
        | true -> " S "
        | false -> "   "
      in
      let east =
        match Grid.has_door grid { x; y } East with
        | true -> " "
        | false -> "|"
      in
      body ^ east)
    |> String.concat
  in
  let top = "+" ^ String.concat (List.init width ~f:(fun _ -> "---+")) in
  let rows =
    List.init height ~f:(fun y -> [ "|" ^ cell_row ~y; "+" ^ horizontal_edge ~y ])
    |> List.concat
  in
  String.concat ~sep:"\n" (top :: rows)

let level_1_grid () =
  let spec = Level_spec.find_exn 1 in
  Grid.generate
    ~width:spec.grid_width
    ~height:spec.grid_height
    ~seed:spec.seed
    ~start:{ x = spec.grid_width / 2; y = spec.grid_height - 1 }

(* The atlas card for Warm-Up, as carved by the baked seed. *)
let%expect_test "level 1 maze" =
  print_endline (render (level_1_grid ()));
  [%expect {|
    +---+---+---+---+---+---+---+---+---+
    |       |       |           |       |
    +   +   +   +   +   +---+   +---+   +
    |   |       |       |       |       |
    +   +---+---+---+---+   +---+   +   +
    |   |   |           |       |   |   |
    +   +   +   +   +   +---+   +   +---+
    |   |       |   |   |       |       |
    +   +---+   +   +---+   +---+---+   +
    |       |   |                   |   |
    +   +   +---+---+---+---+---+   +   +
    |   |             S |               |
    +---+---+---+---+---+---+---+---+---+
    |}]

let%expect_test "generation is deterministic" =
  let first = render (level_1_grid ()) in
  let second = render (level_1_grid ()) in
  print_s [%sexp (String.equal first second : bool)];
  [%expect {| true |}]

(* Pins every atlas constraint the seeds were searched for: the dead-end
   count of each level's maze. A diff here means [Grid] generation changed
   order somewhere — re-bake seeds before trusting anything else. *)
let%expect_test "atlas dead-end counts hold for baked seeds" =
  List.iter Level_spec.all ~f:(fun spec ->
    let grid =
      Grid.generate
        ~width:spec.grid_width
        ~height:spec.grid_height
        ~seed:spec.seed
        ~start:{ x = spec.grid_width / 2; y = spec.grid_height - 1 }
    in
    let dead_ends = Grid.dead_end_count grid in
    let matches_atlas = dead_ends = spec.dead_ends in
    print_endline
      [%string
        "L%{spec.index#Int} %{spec.name}: %{spec.grid_width#Int}x%{spec.grid_height#Int} \
         dead ends %{dead_ends#Int} (atlas %{spec.dead_ends#Int}) \
         %{(if matches_atlas then \"ok\" else \"MISMATCH\")}"]);
  [%expect {|
    L1 Warm-Up: 9x6 dead ends 7 (atlas 7) ok
    L2 The Fork: 11x7 dead ends 12 (atlas 12) ok
    L3 Crosshatch: 13x8 dead ends 15 (atlas 15) ok
    L4 Switchyard: 15x10 dead ends 15 (atlas 15) ok
    L5 First Squeeze: 18x12 dead ends 22 (atlas 22) ok
    L6 The Thicket: 21x14 dead ends 29 (atlas 29) ok
    L7 The Tangle: 24x16 dead ends 48 (atlas 48) ok
    L8 The Grind: 28x18 dead ends 55 (atlas 55) ok
    L9 Hairline: 32x21 dead ends 76 (atlas 76) ok
    L10 The Needle: 36x24 dead ends 92 (atlas 92) ok
    |}]
