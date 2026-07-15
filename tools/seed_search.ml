(* Bakes the per-level seeds recorded in [Level_spec]. For each level it
   scans seeds upward from 1 and prints the first whose maze both matches
   the atlas dead-end count and admits a full goal/pinch placement in
   [Geometry.build]. Paste the printed [seed = ...] values into
   [lib/maze/level_spec.ml]; the expect tests in [lib/maze/test] then pin
   them. *)

open! Core
open Knot_maze

let seed_cap = 500_000

let search (spec : Level_spec.t) =
  let start : Grid.Cell.t =
    { x = spec.grid_width / 2; y = spec.grid_height - 1 }
  in
  let rec scan candidate =
    match candidate > seed_cap with
    | true -> None
    | false ->
      let grid =
        Grid.generate
          ~width:spec.grid_width
          ~height:spec.grid_height
          ~seed:candidate
          ~start
      in
      (match Grid.dead_end_count grid = spec.dead_ends with
       | false -> scan (candidate + 1)
       | true ->
         (match Geometry.build { spec with seed = candidate } with
          | Ok _ -> Some candidate
          | Error _ -> scan (candidate + 1)))
  in
  scan 1

let () =
  List.iter Level_spec.all ~f:(fun spec ->
    match search spec with
    | Some seed ->
      print_endline
        [%string
          "level %{spec.index#Int} (%{spec.name}): seed = %{seed#Int} (dead ends \
           %{spec.dead_ends#Int})"]
    | None ->
      print_endline
        [%string
          "level %{spec.index#Int} (%{spec.name}): NO SEED under %{seed_cap#Int} — \
           relax the dead-end target"])
