(* 5x7 bitmap font (A-Z, 0-9, punctuation), the only typeface in the game.
   Glyphs are 7 rows (top first) of 5 columns; 'X' = pixel on. Drawn by
   render.ml as fill_rects at integer scales. Lowercase maps to uppercase. *)

let rows = 7
let cols = 5
let advance = 6 (* columns per character including 1 column of spacing *)

let blank = [| "....."; "....."; "....."; "....."; "....."; "....."; "....." |]

let glyph c =
  match Char.uppercase_ascii c with
  | 'A' -> [| ".XXX."; "X...X"; "X...X"; "XXXXX"; "X...X"; "X...X"; "X...X" |]
  | 'B' -> [| "XXXX."; "X...X"; "X...X"; "XXXX."; "X...X"; "X...X"; "XXXX." |]
  | 'C' -> [| ".XXX."; "X...X"; "X...."; "X...."; "X...."; "X...X"; ".XXX." |]
  | 'D' -> [| "XXXX."; "X...X"; "X...X"; "X...X"; "X...X"; "X...X"; "XXXX." |]
  | 'E' -> [| "XXXXX"; "X...."; "X...."; "XXXX."; "X...."; "X...."; "XXXXX" |]
  | 'F' -> [| "XXXXX"; "X...."; "X...."; "XXXX."; "X...."; "X...."; "X...." |]
  | 'G' -> [| ".XXX."; "X...X"; "X...."; "X.XXX"; "X...X"; "X...X"; ".XXX." |]
  | 'H' -> [| "X...X"; "X...X"; "X...X"; "XXXXX"; "X...X"; "X...X"; "X...X" |]
  | 'I' -> [| "XXXXX"; "..X.."; "..X.."; "..X.."; "..X.."; "..X.."; "XXXXX" |]
  | 'J' -> [| "..XXX"; "...X."; "...X."; "...X."; "...X."; "X..X."; ".XX.." |]
  | 'K' -> [| "X...X"; "X..X."; "X.X.."; "XX..."; "X.X.."; "X..X."; "X...X" |]
  | 'L' -> [| "X...."; "X...."; "X...."; "X...."; "X...."; "X...."; "XXXXX" |]
  | 'M' -> [| "X...X"; "XX.XX"; "X.X.X"; "X.X.X"; "X...X"; "X...X"; "X...X" |]
  | 'N' -> [| "X...X"; "XX..X"; "X.X.X"; "X..XX"; "X...X"; "X...X"; "X...X" |]
  | 'O' -> [| ".XXX."; "X...X"; "X...X"; "X...X"; "X...X"; "X...X"; ".XXX." |]
  | 'P' -> [| "XXXX."; "X...X"; "X...X"; "XXXX."; "X...."; "X...."; "X...." |]
  | 'Q' -> [| ".XXX."; "X...X"; "X...X"; "X...X"; "X.X.X"; "X..X."; ".XX.X" |]
  | 'R' -> [| "XXXX."; "X...X"; "X...X"; "XXXX."; "X.X.."; "X..X."; "X...X" |]
  | 'S' -> [| ".XXXX"; "X...."; "X...."; ".XXX."; "....X"; "....X"; "XXXX." |]
  | 'T' -> [| "XXXXX"; "..X.."; "..X.."; "..X.."; "..X.."; "..X.."; "..X.." |]
  | 'U' -> [| "X...X"; "X...X"; "X...X"; "X...X"; "X...X"; "X...X"; ".XXX." |]
  | 'V' -> [| "X...X"; "X...X"; "X...X"; "X...X"; "X...X"; ".X.X."; "..X.." |]
  | 'W' -> [| "X...X"; "X...X"; "X...X"; "X.X.X"; "X.X.X"; "XX.XX"; "X...X" |]
  | 'X' -> [| "X...X"; "X...X"; ".X.X."; "..X.."; ".X.X."; "X...X"; "X...X" |]
  | 'Y' -> [| "X...X"; "X...X"; ".X.X."; "..X.."; "..X.."; "..X.."; "..X.." |]
  | 'Z' -> [| "XXXXX"; "....X"; "...X."; "..X.."; ".X..."; "X...."; "XXXXX" |]
  | '0' -> [| ".XXX."; "X...X"; "X..XX"; "X.X.X"; "XX..X"; "X...X"; ".XXX." |]
  | '1' -> [| "..X.."; ".XX.."; "..X.."; "..X.."; "..X.."; "..X.."; "XXXXX" |]
  | '2' -> [| ".XXX."; "X...X"; "....X"; "...X."; "..X.."; ".X..."; "XXXXX" |]
  | '3' -> [| "XXXXX"; "....X"; "...X."; "..XX."; "....X"; "X...X"; ".XXX." |]
  | '4' -> [| "...X."; "..XX."; ".X.X."; "X..X."; "XXXXX"; "...X."; "...X." |]
  | '5' -> [| "XXXXX"; "X...."; "XXXX."; "....X"; "....X"; "X...X"; ".XXX." |]
  | '6' -> [| "..XX."; ".X..."; "X...."; "XXXX."; "X...X"; "X...X"; ".XXX." |]
  | '7' -> [| "XXXXX"; "....X"; "...X."; "..X.."; ".X..."; ".X..."; ".X..." |]
  | '8' -> [| ".XXX."; "X...X"; "X...X"; ".XXX."; "X...X"; "X...X"; ".XXX." |]
  | '9' -> [| ".XXX."; "X...X"; "X...X"; ".XXXX"; "....X"; "...X."; ".XX.." |]
  | '.' -> [| "....."; "....."; "....."; "....."; "....."; ".XX.."; ".XX.." |]
  | ':' -> [| "....."; ".XX.."; ".XX.."; "....."; ".XX.."; ".XX.."; "....." |]
  | '/' -> [| "....X"; "....X"; "...X."; "..X.."; ".X..."; "X...."; "X...." |]
  | '!' -> [| "..X.."; "..X.."; "..X.."; "..X.."; "..X.."; "....."; "..X.." |]
  | '?' -> [| ".XXX."; "X...X"; "....X"; "...X."; "..X.."; "....."; "..X.." |]
  | '-' -> [| "....."; "....."; "....."; "XXXXX"; "....."; "....."; "....." |]
  | ',' -> [| "....."; "....."; "....."; "....."; ".XX.."; "..X.."; ".X..." |]
  | '\'' -> [| "..X.."; "..X.."; ".X..."; "....."; "....."; "....."; "....." |]
  | '#' -> [| ".X.X."; ".X.X."; "XXXXX"; ".X.X."; "XXXXX"; ".X.X."; ".X.X." |]
  | '%' -> [| "XX..X"; "XX..X"; "...X."; "..X.."; ".X..."; "X..XX"; "X..XX" |]
  | '+' -> [| "....."; "..X.."; "..X.."; "XXXXX"; "..X.."; "..X.."; "....." |]
  | '(' -> [| "...X."; "..X.."; ".X..."; ".X..."; ".X..."; "..X.."; "...X." |]
  | ')' -> [| ".X..."; "..X.."; "...X."; "...X."; "...X."; "..X.."; ".X..." |]
  | '_' -> [| "....."; "....."; "....."; "....."; "....."; "....."; "XXXXX" |]
  | _ -> blank

(* Is the glyph pixel at (col, row) lit? Out-of-bounds = unlit. Used by the
   renderer to round only OUTER pixel corners (neighbors keep seams solid). *)
let lit c ~col ~row =
  col >= 0 && col < cols && row >= 0 && row < rows && (glyph c).(row).[col] = 'X'

(* Iterate lit pixels of [text]: callback gets the character index and the
   (col, row) of each lit pixel, row 0 = top. Renderer does the scaling. *)
let iter_pixels text f =
  String.iteri
    (fun i c ->
      let g = glyph c in
      for row = 0 to rows - 1 do
        for col = 0 to cols - 1 do
          if g.(row).[col] = 'X' then f ~i ~col ~row
        done
      done)
    text

let text_width ~scale text =
  match String.length text with
  | 0 -> 0
  | n -> (n * advance - 1) * scale

let text_height ~scale = rows * scale
