(* [mulberry32], transliterated from the reference JS:

     t  = (state += 0x6D2B79F5)
     t  = imul(t ^ (t >>> 15), t | 1)
     t ^= t + imul(t ^ (t >>> 7), t | 61)
     return (t ^ (t >>> 14)) >>> 0

   All arithmetic must wrap at 32 bits, hence [Int32] throughout. *)

open! Core

type t = { mutable state : Int32.t }

let create ~seed = { state = Int32.of_int_trunc seed }

let state_increment = 0x6D2B79F5l

let next_uint32 t =
  t.state <- Int32.( + ) t.state state_increment;
  let x0 = t.state in
  let x1 =
    Int32.( * )
      (Int32.bit_xor x0 (Int32.shift_right_logical x0 15))
      (Int32.bit_or x0 1l)
  in
  let x2 =
    Int32.bit_xor
      x1
      (Int32.( + )
         x1
         (Int32.( * )
            (Int32.bit_xor x1 (Int32.shift_right_logical x1 7))
            (Int32.bit_or x1 61l)))
  in
  Int32.bit_xor x2 (Int32.shift_right_logical x2 14)

let next_int t ~bound =
  if bound <= 0
  then raise_s [%message "Rng.next_int: bound must be positive" (bound : int)];
  let top_31_bits = Int32.shift_right_logical (next_uint32 t) 1 in
  Int32.to_int_trunc top_31_bits % bound
