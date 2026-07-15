open! Core
open Js_of_ocaml

(* WebAudio has no typed js_of_ocaml bindings; everything here goes through
   [Js.Unsafe] against the (very stable) AudioContext API. *)

type t =
  { mutable context : Js.Unsafe.any option
  ; mutable enabled : bool
  ; mutable dance_interval : Js.Unsafe.any option
  }

let create () = { context = None; enabled = true; dance_interval = None }

let is_defined (value : Js.Unsafe.any) =
  not (phys_equal value (Js.Unsafe.pure_js_expr "undefined"))

let audio_context_class () =
  let global name = Js.Unsafe.get Js.Unsafe.global (Js.string name) in
  let candidate = global "AudioContext" in
  match is_defined candidate with
  | true -> Some candidate
  | false ->
    let webkit = global "webkitAudioContext" in
    (match is_defined webkit with
     | true -> Some webkit
     | false -> None)

let unlock t =
  (match t.context with
   | Some context ->
     Js.Unsafe.meth_call context "resume" [||] |> (ignore : Js.Unsafe.any -> unit)
   | None ->
     (match audio_context_class () with
      | None -> ()
      | Some cls -> t.context <- Some (Js.Unsafe.new_obj cls [||])));
  ()

let set_enabled t enabled = t.enabled <- enabled
let is_enabled t = t.enabled

let current_time context : float = Js.Unsafe.get context (Js.string "currentTime")

(* One enveloped oscillator note. [shape]: "sine" for chimes, "square" for
   the dance tune. *)
let note t ~freq ~at ~duration ~gain ~shape =
  match t.enabled, t.context with
  | false, _ | _, None -> ()
  | true, Some context ->
    let oscillator = Js.Unsafe.meth_call context "createOscillator" [||] in
    let gain_node = Js.Unsafe.meth_call context "createGain" [||] in
    let start = current_time context +. at in
    Js.Unsafe.set oscillator (Js.string "type") (Js.string shape);
    Js.Unsafe.set
      (Js.Unsafe.get oscillator (Js.string "frequency"))
      (Js.string "value")
      freq;
    let gain_param = Js.Unsafe.get gain_node (Js.string "gain") in
    let set_gain_at value time =
      Js.Unsafe.meth_call
        gain_param
        "setValueAtTime"
        [| Js.Unsafe.inject value; Js.Unsafe.inject time |]
      |> (ignore : Js.Unsafe.any -> unit)
    in
    set_gain_at 0.0001 start;
    Js.Unsafe.meth_call
      gain_param
      "exponentialRampToValueAtTime"
      [| Js.Unsafe.inject gain; Js.Unsafe.inject (start +. 0.02) |]
    |> (ignore : Js.Unsafe.any -> unit);
    Js.Unsafe.meth_call
      gain_param
      "exponentialRampToValueAtTime"
      [| Js.Unsafe.inject 0.0001; Js.Unsafe.inject (start +. duration) |]
    |> (ignore : Js.Unsafe.any -> unit);
    Js.Unsafe.meth_call oscillator "connect" [| Js.Unsafe.inject gain_node |]
    |> (ignore : Js.Unsafe.any -> unit);
    Js.Unsafe.meth_call
      gain_node
      "connect"
      [| Js.Unsafe.inject (Js.Unsafe.get context (Js.string "destination")) |]
    |> (ignore : Js.Unsafe.any -> unit);
    Js.Unsafe.meth_call oscillator "start" [| Js.Unsafe.inject start |]
    |> (ignore : Js.Unsafe.any -> unit);
    Js.Unsafe.meth_call oscillator "stop" [| Js.Unsafe.inject (start +. duration +. 0.05) |]
    |> (ignore : Js.Unsafe.any -> unit)

let chime t notes =
  List.iteri notes ~f:(fun index freq ->
    note
      t
      ~freq
      ~at:(0.09 *. Float.of_int index)
      ~duration:0.35
      ~gain:0.12
      ~shape:"sine")

let chime_plate t = chime t [ 659.; 880. ]
let chime_unlock t = chime t [ 523.; 659.; 784. ]
let chime_clear t = chime t [ 523.; 659.; 784.; 1047. ]
let chime_won t = chime t [ 392.; 523.; 659.; 784.; 1047.; 1319. ]

(* The dancing-friend tune: a bouncy two-bar loop. Loud relative to the
   chimes — it is the prank — but capped well below ear-hurting. *)
let dance_bass = [ 110.; 110.; 146.83; 146.83; 98.; 98.; 130.81; 146.83 ]
let dance_melody = [ 392.; 440.; 523.25; 440.; 587.33; 523.25; 440.; 392. ]
let dance_step_seconds = 0.21

let dance_burst t =
  List.iteri dance_bass ~f:(fun index freq ->
    note
      t
      ~freq
      ~at:(dance_step_seconds *. Float.of_int index)
      ~duration:0.18
      ~gain:0.22
      ~shape:"square");
  List.iteri dance_melody ~f:(fun index freq ->
    note
      t
      ~freq
      ~at:(dance_step_seconds *. Float.of_int index)
      ~duration:0.15
      ~gain:0.16
      ~shape:"square")

let dance_stop t =
  match t.dance_interval with
  | None -> ()
  | Some id ->
    Js.Unsafe.meth_call Js.Unsafe.global "clearInterval" [| Js.Unsafe.inject id |]
    |> (ignore : Js.Unsafe.any -> unit);
    t.dance_interval <- None

let dance_start t =
  unlock t;
  dance_stop t;
  dance_burst t;
  let loop_ms = dance_step_seconds *. Float.of_int (List.length dance_bass) *. 1000. in
  let id =
    Js.Unsafe.meth_call
      Js.Unsafe.global
      "setInterval"
      [| Js.Unsafe.inject (Js.Unsafe.callback (fun () -> dance_burst t))
       ; Js.Unsafe.inject loop_ms
      |]
  in
  t.dance_interval <- Some id
