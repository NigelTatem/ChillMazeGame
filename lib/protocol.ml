(* Wire protocol shared by client and server: newline-delimited JSON, one
   message per line. Video bytes travel as base64 chunks (64KB raw per
   chunk) — base64 is implemented here to stay inside the approved package
   set. The maze itself is never sent: START carries only seed + N. *)

let version = 1
let chunk_size = 64 * 1024

(* ---- base64 ---------------------------------------------------------------- *)

let b64_alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let b64_encode s =
  let n = String.length s in
  let buf = Buffer.create ((n + 2) / 3 * 4) in
  let get i = if i < n then Char.code s.[i] else 0 in
  let i = ref 0 in
  while !i < n do
    let b0 = get !i and b1 = get (!i + 1) and b2 = get (!i + 2) in
    let triple = (b0 lsl 16) lor (b1 lsl 8) lor b2 in
    Buffer.add_char buf b64_alphabet.[(triple lsr 18) land 63];
    Buffer.add_char buf b64_alphabet.[(triple lsr 12) land 63];
    Buffer.add_char buf (if !i + 1 < n then b64_alphabet.[(triple lsr 6) land 63] else '=');
    Buffer.add_char buf (if !i + 2 < n then b64_alphabet.[triple land 63] else '=');
    i := !i + 3
  done;
  Buffer.contents buf

let b64_decode_char c =
  match c with
  | 'A' .. 'Z' -> Char.code c - 65
  | 'a' .. 'z' -> Char.code c - 97 + 26
  | '0' .. '9' -> Char.code c - 48 + 52
  | '+' -> 62
  | '/' -> 63
  | _ -> invalid_arg "b64_decode"

let b64_decode s =
  let n = String.length s in
  if n mod 4 <> 0 then invalid_arg "b64_decode: length";
  let buf = Buffer.create (n / 4 * 3) in
  let i = ref 0 in
  while !i < n do
    let c0 = s.[!i] and c1 = s.[!i + 1] and c2 = s.[!i + 2] and c3 = s.[!i + 3] in
    let pad2 = c2 = '=' and pad3 = c3 = '=' in
    let v0 = b64_decode_char c0 and v1 = b64_decode_char c1 in
    let v2 = if pad2 then 0 else b64_decode_char c2 in
    let v3 = if pad3 then 0 else b64_decode_char c3 in
    let triple = (v0 lsl 18) lor (v1 lsl 12) lor (v2 lsl 6) lor v3 in
    Buffer.add_char buf (Char.chr ((triple lsr 16) land 255));
    if not pad2 then Buffer.add_char buf (Char.chr ((triple lsr 8) land 255));
    if not pad3 then Buffer.add_char buf (Char.chr (triple land 255));
    i := !i + 4
  done;
  Buffer.contents buf

(* ---- types ------------------------------------------------------------------ *)

type video_status =
  | No_video
  | Uploading of int (* percent *)
  | Has_video of string (* filename, shown only to the owner; others see status *)
  | Default_video

type player_info = {
  pid : int;
  pname : string;
  chr : int option; (* claimed character 0..3 *)
  ready : bool;
  vstatus : video_status;
}

type msg =
  (* handshake / lobby *)
  (* code = None hosts a fresh room; Some code joins that room. create with
     Some code means "host under this exact code" (make the room if missing) —
     used by pre-wired demo desktops that share a fixed code. *)
  | Hello of { name : string; ver : int; code : string option; create : bool }
  | Welcome of { player_id : int; room_code : string }
  | Reject of { reason : string }
  | Lobby_state of { players : player_info list; host : int }
  | Pick_char of { chr : int }
  | Set_ready of { ready : bool }
  (* video transfer (C->S upload, then S->C fan-out with owner set) *)
  | Vid_meta of { owner : int; fname : string; size : int; md5 : string }
  | Vid_data of { owner : int; data_b64 : string }
  | Vid_done of { owner : int }
  | Vid_ok of { owner : int }
  (* game *)
  | Request_start of { harder : bool; rematch : bool }
    (* host only; harder = HARDER MAZE; rematch skips the ready check *)
  | Request_lobby (* host, from win/blame screens *)
  | To_lobby (* server echo: everyone returns to the lobby *)
  | Start of { seed : int64; n : int; assignments : (int * int) list (* pid, section *) }
  | Cursor of { x : float; y : float }
  | Cursors of { cursors : (int * float * float) list }
  | Finish
  | Finished of { player : int; time : float }
  | Key_get (* C->S: I grabbed my section's key *)
  | Key_got of { player : int } (* S->C broadcast, so remote pads update too *)
  | Gate_open of { gate : int; t : float }
  | Loss of { x : float; y : float }
  | Loss_all of { culprit : int; video_owner : int option; t : float }
  | Win of { times : (int * float) list; seed : int64 }
  (* prank video skip vote: any player can vote once per round; server
     broadcasts the running tally and, once a majority is reached, Skip_now *)
  | Vote_skip
  | Skip_tally of { count : int; needed : int }
  | Skip_now
  | Ping_emote of { x : float; y : float }
  | Ping of { player : int; x : float; y : float }
  (* connection management *)
  | Pause of { retry : int }
  | Resume
  | Bye of { player : int }
  | Toast of { error : bool; text : string }

(* ---- json ------------------------------------------------------------------- *)

open Yojson.Safe.Util

let vstatus_to_json = function
  | No_video -> `String "none"
  | Uploading pct -> `Assoc [ ("uploading", `Int pct) ]
  | Has_video fname -> `Assoc [ ("file", `String fname) ]
  | Default_video -> `String "default"

let vstatus_of_json = function
  | `String "none" -> No_video
  | `String "default" -> Default_video
  | `Assoc [ ("uploading", `Int pct) ] -> Uploading pct
  | `Assoc [ ("file", `String fname) ] -> Has_video fname
  | j -> raise (Type_error ("vstatus", j))

let player_to_json p =
  `Assoc
    [ ("id", `Int p.pid); ("name", `String p.pname);
      ("chr", match p.chr with None -> `Null | Some c -> `Int c);
      ("ready", `Bool p.ready); ("video", vstatus_to_json p.vstatus) ]

let player_of_json j =
  { pid = j |> member "id" |> to_int;
    pname = j |> member "name" |> to_string;
    chr = (match j |> member "chr" with `Null -> None | c -> Some (to_int c));
    ready = j |> member "ready" |> to_bool;
    vstatus = j |> member "video" |> vstatus_of_json }

let tag t fields = `Assoc (("t", `String t) :: fields)

let to_json = function
  | Hello { name; ver; code; create } ->
    tag "hello"
      (("name", `String name) :: ("ver", `Int ver)
      :: ((match code with Some c -> [ ("code", `String c) ] | None -> [])
         @ if create then [ ("create", `Bool true) ] else []))
  | Welcome { player_id; room_code } ->
    tag "welcome" [ ("id", `Int player_id); ("code", `String room_code) ]
  | Reject { reason } -> tag "reject" [ ("reason", `String reason) ]
  | Lobby_state { players; host } ->
    tag "lobby" [ ("players", `List (List.map player_to_json players)); ("host", `Int host) ]
  | Pick_char { chr } -> tag "pick" [ ("chr", `Int chr) ]
  | Set_ready { ready } -> tag "ready" [ ("ready", `Bool ready) ]
  | Vid_meta { owner; fname; size; md5 } ->
    tag "vid_meta"
      [ ("owner", `Int owner); ("name", `String fname); ("size", `Int size);
        ("md5", `String md5) ]
  | Vid_data { owner; data_b64 } ->
    tag "vid_data" [ ("owner", `Int owner); ("data", `String data_b64) ]
  | Vid_done { owner } -> tag "vid_done" [ ("owner", `Int owner) ]
  | Vid_ok { owner } -> tag "vid_ok" [ ("owner", `Int owner) ]
  | Request_start { harder; rematch } ->
    tag "request_start" [ ("harder", `Bool harder); ("rematch", `Bool rematch) ]
  | Request_lobby -> tag "request_lobby" []
  | To_lobby -> tag "to_lobby" []
  | Start { seed; n; assignments } ->
    tag "start"
      [ ("seed", `String (Int64.to_string seed)); ("n", `Int n);
        ("assign", `List (List.map (fun (p, s) -> `List [ `Int p; `Int s ]) assignments)) ]
  | Cursor { x; y } -> tag "cursor" [ ("x", `Float x); ("y", `Float y) ]
  | Cursors { cursors } ->
    tag "cursors"
      [ ("c", `List (List.map (fun (p, x, y) -> `List [ `Int p; `Float x; `Float y ]) cursors)) ]
  | Finish -> tag "finish" []
  | Finished { player; time } -> tag "finished" [ ("player", `Int player); ("time", `Float time) ]
  | Key_get -> tag "key_get" []
  | Key_got { player } -> tag "key_got" [ ("player", `Int player) ]
  | Gate_open { gate; t } -> tag "gate_open" [ ("gate", `Int gate); ("time", `Float t) ]
  | Loss { x; y } -> tag "loss" [ ("x", `Float x); ("y", `Float y) ]
  | Loss_all { culprit; video_owner; t } ->
    tag "loss_all"
      [ ("culprit", `Int culprit);
        ("video_owner", match video_owner with None -> `Null | Some o -> `Int o);
        ("time", `Float t) ]
  | Win { times; seed } ->
    tag "win"
      [ ("times", `List (List.map (fun (p, t) -> `List [ `Int p; `Float t ]) times));
        ("seed", `String (Int64.to_string seed)) ]
  | Vote_skip -> tag "vote_skip" []
  | Skip_tally { count; needed } ->
    tag "skip_tally" [ ("count", `Int count); ("needed", `Int needed) ]
  | Skip_now -> tag "skip_now" []
  | Ping_emote { x; y } -> tag "ping_emote" [ ("x", `Float x); ("y", `Float y) ]
  | Ping { player; x; y } ->
    tag "ping" [ ("player", `Int player); ("x", `Float x); ("y", `Float y) ]
  | Pause { retry } -> tag "pause" [ ("retry", `Int retry) ]
  | Resume -> tag "resume" []
  | Bye { player } -> tag "bye" [ ("player", `Int player) ]
  | Toast { error; text } -> tag "toast" [ ("error", `Bool error); ("text", `String text) ]

let num j = match j with `Int i -> float_of_int i | `Float f -> f | _ -> raise (Type_error ("num", j))

let of_json j =
  match j |> member "t" |> to_string with
  | "hello" ->
    Hello
      { name = j |> member "name" |> to_string;
        ver = j |> member "ver" |> to_int;
        code = (match j |> member "code" with `String c -> Some c | _ -> None);
        create = (match j |> member "create" with `Bool b -> b | _ -> false) }
  | "welcome" ->
    Welcome { player_id = j |> member "id" |> to_int; room_code = j |> member "code" |> to_string }
  | "reject" -> Reject { reason = j |> member "reason" |> to_string }
  | "lobby" ->
    Lobby_state
      { players = j |> member "players" |> to_list |> List.map player_of_json;
        host = j |> member "host" |> to_int }
  | "pick" -> Pick_char { chr = j |> member "chr" |> to_int }
  | "ready" -> Set_ready { ready = j |> member "ready" |> to_bool }
  | "vid_meta" ->
    Vid_meta
      { owner = j |> member "owner" |> to_int; fname = j |> member "name" |> to_string;
        size = j |> member "size" |> to_int; md5 = j |> member "md5" |> to_string }
  | "vid_data" ->
    Vid_data { owner = j |> member "owner" |> to_int; data_b64 = j |> member "data" |> to_string }
  | "vid_done" -> Vid_done { owner = j |> member "owner" |> to_int }
  | "vid_ok" -> Vid_ok { owner = j |> member "owner" |> to_int }
  | "request_start" ->
    Request_start
      { harder = j |> member "harder" |> to_bool; rematch = j |> member "rematch" |> to_bool }
  | "request_lobby" -> Request_lobby
  | "to_lobby" -> To_lobby
  | "start" ->
    Start
      { seed = Int64.of_string (j |> member "seed" |> to_string);
        n = j |> member "n" |> to_int;
        assignments =
          j |> member "assign" |> to_list
          |> List.map (function
               | `List [ `Int p; `Int s ] -> (p, s)
               | x -> raise (Type_error ("assign", x))) }
  | "cursor" -> Cursor { x = num (j |> member "x"); y = num (j |> member "y") }
  | "cursors" ->
    Cursors
      { cursors =
          j |> member "c" |> to_list
          |> List.map (function
               | `List [ `Int p; x; y ] -> (p, num x, num y)
               | x -> raise (Type_error ("cursors", x))) }
  | "finish" -> Finish
  | "finished" ->
    Finished { player = j |> member "player" |> to_int; time = num (j |> member "time") }
  | "key_get" -> Key_get
  | "key_got" -> Key_got { player = j |> member "player" |> to_int }
  | "gate_open" -> Gate_open { gate = j |> member "gate" |> to_int; t = num (j |> member "time") }
  | "loss" -> Loss { x = num (j |> member "x"); y = num (j |> member "y") }
  | "loss_all" ->
    Loss_all
      { culprit = j |> member "culprit" |> to_int;
        video_owner =
          (match j |> member "video_owner" with `Null -> None | o -> Some (to_int o));
        t = num (j |> member "time") }
  | "win" ->
    Win
      { times =
          j |> member "times" |> to_list
          |> List.map (function
               | `List [ `Int p; t ] -> (p, num t)
               | x -> raise (Type_error ("times", x)));
        seed = Int64.of_string (j |> member "seed" |> to_string) }
  | "vote_skip" -> Vote_skip
  | "skip_tally" ->
    Skip_tally { count = j |> member "count" |> to_int; needed = j |> member "needed" |> to_int }
  | "skip_now" -> Skip_now
  | "ping_emote" -> Ping_emote { x = num (j |> member "x"); y = num (j |> member "y") }
  | "ping" ->
    Ping
      { player = j |> member "player" |> to_int; x = num (j |> member "x");
        y = num (j |> member "y") }
  | "pause" -> Pause { retry = j |> member "retry" |> to_int }
  | "resume" -> Resume
  | "bye" -> Bye { player = j |> member "player" |> to_int }
  | "toast" -> Toast { error = j |> member "error" |> to_bool; text = j |> member "text" |> to_string }
  | t -> failwith ("unknown message: " ^ t)

let encode m = Yojson.Safe.to_string (to_json m)
let decode line = of_json (Yojson.Safe.from_string line)
