(* Prank video pipeline.

   UPLOAD (client, lobby): validate ext/size, md5, chop into 64KB chunks,
   base64 into Vid_data messages. The server stores bytes and fans out to
   every other client before the countdown can start.

   PRE-BAKE (client, on receipt): if ffmpeg is available, extract 640x360
   PPM frames @15fps + audio.wav into a temp dir. Graphics can't decode
   video; we blit pre-extracted frames and shell out for audio.

   PLAY ON LOSS: fullscreen on void with caption + progress bar; frame index
   is chosen from elapsed wall time, so slow blits just skip frames (the
   spec's "resync" behaviour). ESC hides it locally after 10s.

   Cut line: if there's no video, no ffmpeg, or extraction failed, [play]
   swaps in a procedural jumpscare + optional scream WAV, invisibly to the
   caller — the module boundary the handoff asks for. *)

let max_bytes = 20 * 1024 * 1024

type baked = { frames : string array; audio : string option }

type stored = {
  owner : int;
  fname : string;
  path : string; (* raw video bytes on disk *)
  mutable bake : baked option;
}

type store = (int, stored) Hashtbl.t

let create_store () : store = Hashtbl.create 4

let work_dir =
  lazy
    (let d = Filename.concat (Filename.get_temp_dir_name ())
               (Printf.sprintf "steady-%d" (Unix.getpid ())) in
     (try Unix.mkdir d 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
     d)

let command_exists cmd = Sys.command (Printf.sprintf "command -v %s >/dev/null 2>&1" cmd) = 0

(* Native file-picker dialog (Graphics has none): zenity on most Linux
   desktops, kdialog on KDE, osascript on macOS. Blocking is fine — it's
   only ever called from the lobby. Returns None if no tool exists or the
   player cancels; the typed-path box remains as the fallback. *)
let choose_file () =
  let cmd =
    if command_exists "zenity" then
      (* the xdotool raise matters on WM-less X servers (e.g. bare VNC),
         where the dialog would otherwise map behind the game window *)
      Some
        "zenity --file-selection --title='PICK A PRANK VIDEO (MP4/WEBM)' \
         --file-filter='Videos | *.mp4 *.webm *.MP4 *.WEBM' 2>/dev/null & pid=$!; sleep 0.5; \
         command -v xdotool >/dev/null 2>&1 && \
         xdotool search --name 'PICK A PRANK VIDEO' windowraise >/dev/null 2>&1; wait $pid"
    else if command_exists "kdialog" then
      Some "kdialog --getopenfilename . 'Videos (*.mp4 *.webm)' 2>/dev/null"
    else if command_exists "osascript" then
      Some
        "osascript -e 'POSIX path of (choose file with prompt \"PICK A PRANK VIDEO\" of type \
         {\"mp4\", \"webm\"})' 2>/dev/null"
    else None
  in
  match cmd with
  | None -> None
  | Some cmd -> (
    try
      let ic = Unix.open_process_in cmd in
      let line = try Some (String.trim (input_line ic)) with End_of_file -> None in
      (match Unix.close_process_in ic with
      | Unix.WEXITED 0 -> ( match line with Some p when p <> "" -> Some p | _ -> None)
      | _ -> None)
    with _ -> None)

let has_picker () =
  command_exists "zenity" || command_exists "kdialog" || command_exists "osascript"

(* ---- remote videos (players joining through the browser can't put files on
   this machine, so the path box also takes a direct http(s) video link) ---- *)

let is_url s =
  let has_prefix p =
    String.length s >= String.length p
    && String.lowercase_ascii (String.sub s 0 (String.length p)) = p
  in
  has_prefix "http://" || has_prefix "https://"

(* Filename from a URL: path basename with the query string dropped, squeezed
   to filesystem-safe chars (it ends up in on-disk paths on every client). *)
let url_filename url =
  let no_query =
    match String.index_opt url '?' with Some i -> String.sub url 0 i | None -> url
  in
  let safe =
    String.map
      (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-' | '_' -> c | _ -> '_')
      (Filename.basename no_query)
  in
  if safe = "" then "linked_video" else safe

(* Download [url] into the work dir and hand back the local path; the caller
   runs [validate] on the result like any picked file. Blocking is fine — like
   the picker, it's only ever called from the lobby. *)
let fetch_url url =
  if not (command_exists "curl") then Error "NO CURL ON THIS MACHINE"
  else begin
    (* own subdir so the basename stays clean — it becomes the shown fname *)
    let dl_dir = Filename.concat (Lazy.force work_dir) "dl" in
    (try Unix.mkdir dl_dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
    let dest = Filename.concat dl_dir (url_filename url) in
    let cmd =
      Printf.sprintf "curl -fsSL --max-time 30 --max-filesize %d -o %s %s 2>/dev/null" max_bytes
        (Filename.quote dest) (Filename.quote url)
    in
    if Sys.command cmd = 0 && Sys.file_exists dest then Ok dest
    else begin
      (try Sys.remove dest with Sys_error _ -> ());
      Error "COULDN'T FETCH THAT LINK"
    end
  end

(* Size of [owner]'s stored video in MB, for the prank-setup row label. *)
let size_mb (store : (int, stored) Hashtbl.t) owner =
  match Hashtbl.find_opt store owner with
  | Some s -> ( try Some (float_of_int (Unix.stat s.path).Unix.st_size /. 1_000_000.) with _ -> None)
  | None -> None

let validate path =
  if not (Sys.file_exists path) then Error "FILE NOT FOUND"
  else
    let ext = String.lowercase_ascii (Filename.extension path) in
    if ext <> ".mp4" && ext <> ".webm" then Error "MP4/WEBM ONLY"
    else
      let size = (Unix.stat path).Unix.st_size in
      if size > max_bytes then Error "OVER 20MB"
      else if size = 0 then Error "EMPTY FILE"
      else Ok size

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let write_file path data =
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () -> output_string oc data)

(* Split raw bytes into base64'd 64KB chunks ready for Vid_data messages. *)
let chunks_of_bytes bytes =
  let n = String.length bytes in
  let rec go i acc =
    if i >= n then List.rev acc
    else
      let len = min Protocol.chunk_size (n - i) in
      go (i + len) (Protocol.b64_encode (String.sub bytes i len) :: acc)
  in
  go 0 []

let md5_hex bytes = Digest.to_hex (Digest.string bytes)

(* ---- pre-bake (ffmpeg) ------------------------------------------------------- *)

let extract path =
  if not (command_exists "ffmpeg") then None
  else begin
    let dir = Filename.concat (Lazy.force work_dir)
                (Printf.sprintf "bake-%s" (Digest.to_hex (Digest.string path))) in
    (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
    let q s = Filename.quote s in
    let frames_cmd =
      Printf.sprintf
        "ffmpeg -y -i %s -t 30 -vf \
         'scale=640:360:force_original_aspect_ratio=decrease,pad=640:360:(ow-iw)/2:(oh-ih)/2' \
         -r 15 %s/f%%04d.ppm >/dev/null 2>&1"
        (q path) (q dir)
    in
    let audio = Filename.concat dir "audio.wav" in
    let audio_cmd = Printf.sprintf "ffmpeg -y -i %s -t 30 %s >/dev/null 2>&1" (q path) (q audio) in
    if Sys.command frames_cmd <> 0 then None
    else begin
      let has_audio = Sys.command audio_cmd = 0 && Sys.file_exists audio in
      let frames =
        Sys.readdir dir |> Array.to_list
        |> List.filter (fun f -> Filename.check_suffix f ".ppm")
        |> List.sort compare
        |> List.map (Filename.concat dir)
        |> Array.of_list
      in
      if Array.length frames = 0 then None
      else Some { frames; audio = (if has_audio then Some audio else None) }
    end
  end

(* Register a received video (bytes already reassembled + md5-verified) and
   pre-bake immediately — receipt happens in the lobby, where a short stall
   is acceptable. *)
let store_video store ~owner ~fname bytes =
  let path = Filename.concat (Lazy.force work_dir) (Printf.sprintf "vid-%d-%s" owner fname) in
  write_file path bytes;
  let s = { owner; fname; path; bake = None } in
  s.bake <- extract path;
  Hashtbl.replace store owner s

(* ---- playback ------------------------------------------------------------------ *)

(* Minimal PPM (P6) parser -> Graphics image scaled x2 (640x360 -> 1280x720). *)
let load_frame path =
  try
    let data = read_file path in
    let pos = ref 0 in
    let token () =
      while !pos < String.length data
            && (data.[!pos] = ' ' || data.[!pos] = '\n' || data.[!pos] = '\t' || data.[!pos] = '\r') do
        incr pos
      done;
      let start = !pos in
      while !pos < String.length data
            && not (data.[!pos] = ' ' || data.[!pos] = '\n' || data.[!pos] = '\t' || data.[!pos] = '\r') do
        incr pos
      done;
      String.sub data start (!pos - start)
    in
    if token () <> "P6" then None
    else begin
      let w = int_of_string (token ()) in
      let h = int_of_string (token ()) in
      let _maxval = token () in
      incr pos; (* single whitespace after header *)
      let base = !pos in
      let m = Array.make_matrix (h * 2) (w * 2) 0 in
      for y = 0 to h - 1 do
        for x = 0 to w - 1 do
          let o = base + (((y * w) + x) * 3) in
          let c =
            (Char.code data.[o] lsl 16) lor (Char.code data.[o + 1] lsl 8) lor Char.code data.[o + 2]
          in
          m.(2 * y).(2 * x) <- c;
          m.(2 * y).((2 * x) + 1) <- c;
          m.((2 * y) + 1).(2 * x) <- c;
          m.((2 * y) + 1).((2 * x) + 1) <- c
        done
      done;
      Some (Graphics.make_image m)
    end
  with _ -> None

let audio_player = lazy (List.find_opt command_exists [ "aplay"; "afplay"; "ffplay" ])

let play_audio path =
  match Lazy.force audio_player with
  | Some "ffplay" ->
    ignore (Sys.command (Printf.sprintf "ffplay -nodisp -autoexit %s >/dev/null 2>&1 &" (Filename.quote path)))
  | Some player ->
    ignore (Sys.command (Printf.sprintf "%s %s >/dev/null 2>&1 &" player (Filename.quote path)))
  | None -> ()

let void = Theme.to_color Theme.void
let paper = Theme.to_color Theme.paper
let poppy = Theme.to_color Theme.poppy
let ink = Theme.to_color Theme.ink

let draw_caption ~caption ~progress =
  Graphics.set_color paper;
  Font.iter_pixels caption (fun ~i ~col ~row ->
      Graphics.fill_rect
        (24 + (((i * Font.advance) + col) * 2))
        (54 - (row * 2))
        2 2);
  (* progress bar along the bottom *)
  Graphics.set_color ink;
  Graphics.fill_rect 0 0 Theme.screen_w 8;
  Graphics.set_color poppy;
  Graphics.fill_rect 0 0 (int_of_float (float_of_int Theme.screen_w *. progress)) 8

(* skip-vote hint, above the caption so the two never overlap *)
let draw_skip_hint text =
  Graphics.set_color poppy;
  Font.iter_pixels text (fun ~i ~col ~row ->
      Graphics.fill_rect
        (24 + (((i * Font.advance) + col) * 2))
        (78 - (row * 2))
        2 2)

(* Procedural jumpscare: the cut-line fallback. 3 seconds of a huge screaming
   face slammed at the screen with stepped shake, plus the fallback WAV. *)
let play_fallback ~caption =
  (match Sys.file_exists "assets/fallback_scream.wav" with
  | true -> play_audio "assets/fallback_scream.wav"
  | false -> ());
  let t0 = Unix.gettimeofday () in
  let dur = 3.0 in
  let rng = Rng.create 1234L in
  while Unix.gettimeofday () -. t0 < dur do
    let elapsed = Unix.gettimeofday () -. t0 in
    Graphics.set_color void;
    Graphics.fill_rect 0 0 Theme.screen_w Theme.screen_h;
    let ox = Rng.int rng 13 - 6 and oy = Rng.int rng 13 - 6 in
    let cx = (Theme.screen_w / 2) + ox and cy = 420 + oy in
    (* face grows over the first 4 frames: x3 slam feel, stepped *)
    let s = if elapsed < 0.07 then 3 else if elapsed < 0.14 then 2 else 1 in
    let r = 260 / s in
    Graphics.set_color paper;
    Graphics.fill_circle cx cy r;
    Graphics.set_color void;
    Graphics.fill_circle (cx - (r / 3)) (cy + (r / 4)) (r / 5);
    Graphics.fill_circle (cx + (r / 3)) (cy + (r / 4)) (r / 5);
    Graphics.fill_ellipse cx (cy - (r / 3)) (r / 4) (r / 3); (* screaming mouth *)
    Graphics.set_color poppy;
    Graphics.fill_ellipse cx (cy - (r / 3)) (r / 6) (r / 5);
    draw_caption ~caption ~progress:(elapsed /. dur);
    Graphics.synchronize ();
    Unix.sleepf (1. /. 30.)
  done

(* Fullscreen playback. Blocking (the round is already over); ESC skips after
   10s. Falls back procedurally if there is nothing playable.

   Skip vote: [poll] is called every frame to drain the network for
   Skip_tally/Skip_now (offline callers just pass [fun () -> []]); pressing
   SPACE either ends playback immediately ([solo], nobody else to vote) or
   casts one vote via [send_vote] and waits for the server's Skip_now. *)
let play (store : store) ~video_owner ~caption ~solo ~poll ~send_vote =
  let baked =
    match video_owner with
    | None -> None
    | Some o -> ( match Hashtbl.find_opt store o with Some s -> s.bake | None -> None)
  in
  match baked with
  | None -> play_fallback ~caption
  | Some { frames; audio } ->
    (match audio with Some a -> play_audio a | None -> ());
    let fps = 15. in
    let total = float_of_int (Array.length frames) /. fps in
    let t0 = Unix.gettimeofday () in
    let finished = ref false in
    let voted = ref false in
    let tally = ref None in
    Graphics.set_color void;
    Graphics.fill_rect 0 0 Theme.screen_w Theme.screen_h;
    while not !finished do
      List.iter
        (function
          | Protocol.Skip_tally { count; needed } -> tally := Some (count, needed)
          | Protocol.Skip_now -> finished := true
          | _ -> ())
        (poll ());
      if not !finished then begin
        let elapsed = Unix.gettimeofday () -. t0 in
        let idx = int_of_float (elapsed *. fps) in
        if elapsed >= total || elapsed >= Game_state.video_max then finished := true
        else begin
          (match load_frame frames.(min idx (Array.length frames - 1)) with
          | Some img -> Graphics.draw_image img 0 40 (* letterboxed on void *)
          | None -> ());
          draw_caption ~caption ~progress:(elapsed /. total);
          Graphics.set_color paper;
          Font.iter_pixels "SIT TIGHT." (fun ~i ~col ~row ->
              Graphics.fill_rect
                (Theme.screen_w - 200 + (((i * Font.advance) + col) * 2))
                (54 - (row * 2)) 2 2);
          draw_skip_hint
            (if solo then "PRESS SPACE TO SKIP"
             else
               match !tally with
               | Some (c, n) -> Printf.sprintf "SPACE TO SKIP - %d/%d VOTED" c n
               | None -> "PRESS SPACE TO VOTE SKIP");
          Graphics.synchronize ();
          (* ESC hides locally after 10s; SPACE votes (or skips solo) any time *)
          while Graphics.key_pressed () do
            match Graphics.read_key () with
            | '\027' when elapsed > Game_state.video_esc_after -> finished := true
            | ' ' when not !voted ->
              voted := true;
              if solo then finished := true else send_vote ()
            | _ -> ()
          done;
          Unix.sleepf (1. /. 30.)
        end
      end
    done
