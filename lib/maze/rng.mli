(** Seeded pseudo-random generator matching JavaScript's [mulberry32].

    The design spec calls for the level atlas to be "generated
    deterministically — algorithm, seeds and full geometry", with the same
    maze appearing on every client. This generator is the seed of that
    determinism: it reproduces the classic [mulberry32] stream bit for bit
    using {!Int32} arithmetic only, so results are identical under native
    compilation (the Dream server) and js_of_ocaml (the browser client),
    where OCaml's boxed [int] semantics differ.

    Used by {!Grid.generate} to drive the recursive-backtracker carver.

    {[
      let rng = Rng.create ~seed:7 in
      let door = Rng.next_int rng ~bound:4 in
      (* [door] is the same value on every platform. *)
    ]} *)

type t

val create : seed:int -> t

(** [next_int t ~bound] advances the stream and returns a value in
    [0, bound). Raises if [bound <= 0]. Derived from the top 31 bits of the
    [mulberry32] output, not a float quotient, to avoid any dependence on
    floating-point rounding. *)
val next_int : t -> bound:int -> int
