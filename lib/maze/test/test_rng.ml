open! Core
open Knot_maze

(* Pins the raw stream. If this diff ever appears, every baked seed in
   [Level_spec] is invalidated — re-run [make seeds]. *)
let%expect_test "mulberry32 stream is stable across platforms" =
  let rng = Rng.create ~seed:42 in
  print_s [%sexp (List.init 10 ~f:(fun _ -> Rng.next_int rng ~bound:1000) : int list)];
  [%expect {| (152 655 928 650 873 989 902 352 645 478) |}]

let%expect_test "distinct seeds diverge" =
  let stream seed =
    let rng = Rng.create ~seed in
    List.init 5 ~f:(fun _ -> Rng.next_int rng ~bound:100)
  in
  print_s [%sexp (stream 1 : int list)];
  print_s [%sexp (stream 2 : int list)];
  [%expect {|
    (1 10 93 16 33)
    (53 4 13 19 96)
    |}]
