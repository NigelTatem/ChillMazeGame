(* Client-side screen state machine + shared timing constants and copy.
   Pure: transitions are driven by elapsed seconds passed in by the caller.

   TITLE -> LOBBY <-> PRANK SETUP -> COUNTDOWN -> PLAYING
     -> (all finished) WIN -> LOBBY
     -> (any wall hit) LOSS SLAM -> PRANK VIDEO -> BLAME REPORT -> LOBBY *)

type screen =
  | Title
  | Lobby
  | Prank_setup
  | Countdown of float (* start time, in caller's clock *)
  | Playing
  | Win_screen
  | Loss_slam of float
  | Loss_video
  | Blame_report

(* timings (seconds) *)
let countdown_step = 0.7 (* x2: steady... / hands ready... — GO!! flashes at unlock *)
let go_flash_duration = 0.5
let slam_duration = 0.8 (* unskippable *)
let shake_duration = 0.3
let banner_duration = 1.5 (* "{NAME} MADE IT!" *)
let toast_duration = 4.0
let gate_fade_duration = 0.24 (* 3 tint swaps *)
let video_max = 30.0
let video_esc_after = 10.0
let trail_sample = 0.03 (* 5 ghosts sampled every 30ms *)
let nametag_hide_speed = 500. (* px/s *)
let pause_silence = 0.6 (* server: any client silent > 600ms -> PAUSE *)

let countdown_labels = [| "STEADY..."; "HANDS READY..." |]

(* Which countdown label to show for [elapsed] since countdown start;
   None = countdown over, go to Playing. *)
let countdown_phase elapsed =
  let i = int_of_float (elapsed /. countdown_step) in
  if i >= Array.length countdown_labels then None else Some i

let quips culprit =
  [| Printf.sprintf "EVERYONE POINT AT %s." culprit;
     Printf.sprintf "%s HAD ONE JOB." culprit;
     Printf.sprintf "A MOMENT OF SILENCE FOR %s'S STEADY HAND." culprit;
     Printf.sprintf "%s'S MOUSE HAS BEEN CONFISCATED." culprit;
     Printf.sprintf "THE WALL SENDS ITS REGARDS, %s." culprit;
     Printf.sprintf "%s BLINKED. THE MAZE DIDN'T." culprit;
     Printf.sprintf "STEADY? %s CHOSE CHAOS." culprit |]

let pick_quip seed culprit =
  let q = quips culprit in
  q.(abs (Hashtbl.hash seed) mod Array.length q)

let win_quips =
  [| "NOBODY TOUCHED ANYTHING. UNBELIEVABLE.";
     "THE WALLS ARE FURIOUS. YOU'RE FREE.";
     "GROUP HUG. CAREFULLY.";
     "STEADY HANDS, COLD BLOOD.";
     "THE MAZE WILL REMEMBER THIS." |]

let pick_win_quip seed = win_quips.(abs (Hashtbl.hash seed) mod Array.length win_quips)

(* Title taglines rotate every few seconds. *)
let taglines =
  [| "A CO-OP MAZE ABOUT NOT TOUCHING THINGS";
     "STEADY HANDS ONLY. NO EXCEPTIONS.";
     "THE WALLS ARE LAVA. BASICALLY.";
     "BREATHE IN. DON'T TOUCH. BREATHE OUT.";
     "YOUR MOUSE IS THE HERO NOW.";
     "ONE TWITCH AND EVERYBODY PAYS." |]

let tagline_at time = taglines.(int_of_float (time /. 4.) mod Array.length taglines)

let fmt_time t =
  let t = max 0. t in
  Printf.sprintf "%d:%02d" (int_of_float t / 60) (int_of_float t mod 60)
