(* Design tokens from the STEADY! design handoff. Pure ints (0xRRGGBB) so the
   module stays testable without a display; Graphics colors are the same
   encoding, so these are used directly as Graphics.color. *)

type rgb = int * int * int

let to_color ((r, g, b) : rgb) : int = (r lsl 16) lor (g lsl 8) lor b

(* Palette *)
let paper = (246, 241, 231)
let paper_dim = (236, 228, 211)
let wall_fill = (233, 224, 203)
let ink = (43, 40, 35)
let ink_soft = (110, 103, 90)
let poppy = (226, 114, 91)
let sky = (95, 158, 199)
let sprout = (127, 169, 107)
let honey = (217, 164, 65)
let void = (20, 18, 15)

(* No alpha in Graphics -> pre-mixed tints against paper.
   tint50 = 0.5*color + 0.5*paper ; tint75 = 0.25*color + 0.75*paper *)
let mix (r1, g1, b1) (r2, g2, b2) num den =
  let m a b = (a * num + b * (den - num) + den / 2) / den in
  (m r1 r2, m g1 g2, m b1 b2)

let tint50 c = mix c paper 1 2
let tint75 c = mix c paper 1 4

(* Characters *)
type shape = Circle | RoundSquare | Triangle | Diamond

type character = { id : int; cname : string; color : rgb; shape : shape }

let characters =
  [| { id = 0; cname = "DOT"; color = poppy; shape = Circle };
     { id = 1; cname = "BOXY"; color = sky; shape = RoundSquare };
     { id = 2; cname = "PIP"; color = sprout; shape = Triangle };
     { id = 3; cname = "GEM"; color = honey; shape = Diamond } |]

let character i = characters.(i)

(* Layout constants *)
let screen_w = 1280
let screen_h = 800
let hud_h = 80

(* Type scales for the 5x7 bitmap font *)
let scale_slam = 8
let scale_title = 5
let scale_label = 3
let scale_small = 2

(* Room codes: WORD-2digits from a 64-word fruit/animal list. *)
let code_words =
  [| "KIWI"; "MANGO"; "PLUM"; "PEACH"; "GRAPE"; "LEMON"; "MELON"; "BERRY";
     "APPLE"; "PEAR"; "FIG"; "DATE"; "GUAVA"; "PAPAYA"; "LYCHEE"; "OLIVE";
     "CHERRY"; "BANANA"; "LIME"; "YUZU"; "PANDA"; "OTTER"; "KOALA"; "GECKO";
     "LEMUR"; "TAPIR"; "DINGO"; "HERON"; "ROBIN"; "FINCH"; "MOOSE"; "BISON";
     "CAMEL"; "LLAMA"; "HIPPO"; "RHINO"; "ZEBRA"; "TIGER"; "PUMA"; "LYNX";
     "SLOTH"; "SKUNK"; "BADGER"; "WEASEL"; "MARMOT"; "WOMBAT"; "QUOKKA"; "DODO";
     "EMU"; "IBIS"; "CRANE"; "STORK"; "RAVEN"; "MAGPIE"; "WREN"; "LARK";
     "TROUT"; "PIKE"; "PERCH"; "SQUID"; "PRAWN"; "CRAB"; "SEAL"; "ORCA" |]

let room_code rng =
  Printf.sprintf "%s-%02d" code_words.(Rng.int rng 64) (Rng.int rng 100)

