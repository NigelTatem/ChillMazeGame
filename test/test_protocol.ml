(* Protocol round-trips: every message survives encode -> decode, and base64
   survives arbitrary bytes. *)

open Steady

let check name cond =
  if cond then Printf.printf "ok - %s\n" name
  else begin
    Printf.printf "FAIL - %s\n" name;
    exit 1
  end

let roundtrip m = Protocol.decode (Protocol.encode m)

let () =
  (* base64 on arbitrary binary data, all padding lengths *)
  let rng = Rng.create 5L in
  for len = 0 to 67 do
    let s = String.init len (fun _ -> Char.chr (Rng.int rng 256)) in
    check
      (Printf.sprintf "b64 roundtrip len=%d" len)
      (Protocol.b64_decode (Protocol.b64_encode s) = s)
  done;
  let msgs : Protocol.msg list =
    [ Hello { name = "AVA"; ver = Protocol.version; code = None; create = false };
      Hello { name = "BEN"; ver = Protocol.version; code = Some "KIWI-42"; create = false };
      Hello { name = "CLEO"; ver = Protocol.version; code = Some "STEADY-42"; create = true };
      Welcome { player_id = 2; room_code = "KIWI-42" };
      Reject { reason = "ROOM FULL (4/4) - SORRY!" };
      Lobby_state
        { players =
            [ { pid = 0; pname = "AVA"; chr = Some 0; ready = true; vstatus = Has_video "cat.mp4" };
              { pid = 1; pname = "BEN"; chr = None; ready = false; vstatus = Uploading 42 };
              { pid = 2; pname = "CLEO"; chr = Some 3; ready = true; vstatus = Default_video };
              { pid = 3; pname = "DEE"; chr = Some 2; ready = false; vstatus = No_video } ];
          host = 0 };
      Pick_char { chr = 3 };
      Set_ready { ready = true };
      Lobby_mouse { x = 320.5; y = 480. };
      Lobby_cursors { cursors = [ (0, 12.5, 700.); (2, 900., 15.25) ] };
      Vid_meta { owner = 1; fname = "prank.webm"; size = 123456; md5 = "d41d8cd98f00b204e9800998ecf8427e" };
      Vid_data { owner = 1; data_b64 = Protocol.b64_encode "hello\x00\xffworld" };
      Vid_done { owner = 1 };
      Vid_ok { owner = 1 };
      Request_start { harder = true; rematch = false };
      Request_lobby;
      To_lobby;
      Start { seed = -1234567890123456789L; n = 3; assignments = [ (0, 0); (1, 2); (3, 1) ] };
      Cursor { x = 12.5; y = 700. };
      Cursors { cursors = [ (0, 1.5, 2.5); (1, 640., 360.25) ] };
      Finish;
      Finished { player = 1; time = 41.2 };
      Gate_open { gate = 0; t = 33.3 };
      Loss { x = 100.; y = 200. };
      Loss_all { culprit = 2; video_owner = Some 1; t = 12.0 };
      Loss_all { culprit = 0; video_owner = None; t = 1.0 };
      Win { times = [ (0, 30.5); (1, 41.0) ]; seed = 42L };
      Ping_emote { x = 5.; y = 6. };
      Ping { player = 3; x = 5.; y = 6. };
      Pause { retry = 2 };
      Resume;
      Bye { player = 1 };
      Toast { error = true; text = "UPLOAD FAILED - OVER 20MB" } ]
  in
  List.iteri
    (fun i msg -> check (Printf.sprintf "msg roundtrip #%d" i) (roundtrip msg = msg))
    msgs;
  (* golden line exactly as the server emits it *)
  let line =
    {|{"t":"lobby","players":[{"id":0,"name":"AVA","chr":0,"ready":false,"video":"none"},{"id":1,"name":"BEN","chr":1,"ready":false,"video":"none"}],"host":0}|}
  in
  (match Protocol.decode line with
  | Protocol.Lobby_state { players; host } ->
    check "golden lobby decode" (List.length players = 2 && host = 0)
  | _ -> check "golden lobby decode" false
  | exception e ->
    Printf.printf "golden lobby decode RAISED: %s\n" (Printexc.to_string e);
    check "golden lobby decode" false);
  (* the wire format is line-friendly: no raw newlines in encoded output *)
  List.iter
    (fun msg -> check "no newline in frame" (not (String.contains (Protocol.encode msg) '\n')))
    msgs;
  print_endline "test_protocol: all passed"
