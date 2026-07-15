open! Core

let paper = 0xF3E9D2
let panel = 0xEFE2C4
let ink = 0x33291F
let corridor = 0xF8F1E0
let red = 0xC8452C
let warm_red = 0xD95B43
let gold = 0xE3A93E
let white = 0xFFFFFF
let muted = 0x8F8069
let pal_colors = [| 0xE07A3F; 0x6F9E4F; 0xC873B8; 0x5B8FD0 |]

let pal_color ~slot =
  match slot >= 0 && slot < Array.length pal_colors with
  | true -> pal_colors.(slot)
  | false -> raise_s [%message "Theme.pal_color: no such slot" (slot : int)]

let lighten color ~amount =
  let channel shift =
    let value = (color lsr shift) land 0xFF in
    let mixed = Float.of_int value +. ((255. -. Float.of_int value) *. amount) in
    Int.clamp_exn (Int.of_float mixed) ~min:0 ~max:255
  in
  (channel 16 lsl 16) lor (channel 8 lsl 8) lor channel 0
