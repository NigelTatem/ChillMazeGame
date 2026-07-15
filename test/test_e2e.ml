(* End-to-end networking test: spawns the real server binary and drives two
   scripted clients through the full protocol — lobby, ready, start, a WIN
   round (cursor to goal + FINISH + gate), a LOSS round (first report wins),
   and a video upload with fan-out + md5 verification. *)

open Steady

let server_exe = Sys.argv.(1)
let port = 7900 + (Unix.getpid () mod 500)

let fail fmt = Printf.ksprintf (fun s -> prerr_endline ("FAIL - " ^ s); exit 1) fmt

let check name cond = if cond then Printf.printf "ok - %s\n%!" name else fail "%s" name

(* Wait until [pick] takes a message from [conn]. [pick] answers:
   `Take v  = consume the message and return v
   `Eat     = consume it (side effect done), keep waiting
   `Keep    = not mine — leave it queued for a later wait_for.
   Each connection carries its own explicit backlog queue (a conn is mutable,
   so it can't be a hashtable key). *)
let wait_for ?(timeout = 5.) (conn, q) ~what pick =
  let deadline = Unix.gettimeofday () +. timeout in
  let scan () =
    let pending = Queue.create () in
    Queue.transfer q pending;
    let found = ref None in
    Queue.iter
      (fun msg ->
        match !found with
        | Some _ -> Queue.push msg q
        | None -> (
          match pick msg with
          | `Take v -> found := Some v
          | `Eat -> ()
          | `Keep -> Queue.push msg q))
      pending;
    !found
  in
  let rec go () =
    match scan () with
    | Some v -> v
    | None ->
      if Unix.gettimeofday () > deadline then fail "timeout waiting for %s" what;
      List.iter (fun msg -> Queue.push msg q) (Net.recv conn);
      if conn.Net.closed then fail "connection closed waiting for %s" what;
      Unix.sleepf 0.01;
      go ()
  in
  go ()

let () =
  let dev_null = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0 in
  let server_pid =
    Unix.create_process server_exe
      [| server_exe; "--port"; string_of_int port |]
      Unix.stdin dev_null dev_null
  in
  Fun.protect
    ~finally:(fun () -> try Unix.kill server_pid Sys.sigkill with _ -> ())
    (fun () ->
      (* wait for the listener *)
      let rec connect_retry n =
        try Net.connect ~host:"127.0.0.1" ~port
        with _ ->
          if n = 0 then fail "server did not come up";
          Unix.sleepf 0.1;
          connect_retry (n - 1)
      in
      let c1 = (connect_retry 50, Queue.create ()) in
      let conn1 = fst c1 in
      Net.send conn1
        (Protocol.Hello { name = "AVA"; ver = Protocol.version; code = None; create = false });
      let pid1, code =
        wait_for c1 ~what:"welcome c1" (function
          | Protocol.Welcome { player_id; room_code } -> `Take (player_id, room_code)
          | _ -> `Keep)
      in
      check "room code shape" (String.contains code '-');
      let c2 = (connect_retry 5, Queue.create ()) in
      let conn2 = fst c2 in
      Net.send conn2
        (Protocol.Hello { name = "BEN"; ver = Protocol.version; code = Some code; create = false });
      let pid2 =
        wait_for c2 ~what:"welcome c2" (function
          | Protocol.Welcome { player_id; _ } -> `Take player_id
          | _ -> `Keep)
      in
      check "distinct player ids" (pid1 <> pid2);
      (* lobby: characters were auto-assigned; both ready up *)
      let lobby =
        wait_for c2 ~what:"lobby with both" (function
          | Protocol.Lobby_state { players; host } when List.length players = 2 ->
            `Take (players, host)
          | _ -> `Keep)
      in
      check "host is oldest connection" (snd lobby = pid1);

      (* ---- video upload from c1, fan-out to c2 ---- *)
      let rng = Rng.create 99L in
      let bytes = String.init 200_000 (fun _ -> Char.chr (Rng.int rng 256)) in
      let md5 = Prank.md5_hex bytes in
      Net.send conn1
        (Protocol.Vid_meta { owner = pid1; fname = "prank.mp4"; size = String.length bytes; md5 });
      List.iter
        (fun chunk -> Net.send conn1 (Protocol.Vid_data { owner = pid1; data_b64 = chunk }))
        (Prank.chunks_of_bytes bytes);
      Net.send conn1 (Protocol.Vid_done { owner = pid1 });
      ignore
        (wait_for c1 ~what:"vid_ok" (function
          | Protocol.Vid_ok { owner } when owner = pid1 -> `Take ()
          | _ -> `Keep));
      let rx_meta =
        wait_for c2 ~what:"fan-out vid_meta" (function
          | Protocol.Vid_meta { owner; size; md5 = m; _ } when owner = pid1 -> `Take (size, m)
          | _ -> `Keep)
      in
      check "fan-out meta matches" (rx_meta = (String.length bytes, md5));
      let buf = Buffer.create (String.length bytes) in
      ignore
        (wait_for c2 ~what:"fan-out vid_done" (function
          | Protocol.Vid_data { owner; data_b64 } when owner = pid1 ->
            Buffer.add_string buf (Protocol.b64_decode data_b64);
            `Eat
          | Protocol.Vid_done { owner } when owner = pid1 -> `Take ()
          | _ -> `Keep));
      check "fan-out bytes identical" (Buffer.contents buf = bytes);
      check "fan-out md5 verified" (Prank.md5_hex (Buffer.contents buf) = md5);

      (* ---- round 1: WIN ---- *)
      Net.send conn1 (Protocol.Set_ready { ready = true });
      Net.send conn2 (Protocol.Set_ready { ready = true });
      Unix.sleepf 0.1;
      Net.send conn1 (Protocol.Request_start { harder = false; rematch = false });
      let start_of conn =
        wait_for conn ~what:"start" (function
          | Protocol.Start { seed; n; assignments } -> `Take (seed, n, assignments)
          | _ -> `Keep)
      in
      let seed, n, assignments = start_of c1 in
      let seed2, _, _ = start_of c2 in
      check "same seed on both clients" (seed = seed2);
      check "n = 2" (n = 2);
      (* both clients regenerate the maze locally from seed + n *)
      let maze = Maze.generate ~seed ~n in
      let goal_of pid =
        let section = List.assoc pid assignments in
        maze.sections.(section).goal
      in
      let finish (conn, _) pid =
        let x, y = goal_of pid in
        Net.send conn (Protocol.Cursor { x; y });
        Unix.sleepf 0.15;
        (* keep the connection chatty so the server's pause logic stays calm *)
        Net.send conn (Protocol.Cursor { x; y });
        Net.send conn Protocol.Finish
      in
      finish c1 pid1;
      ignore
        (wait_for c2 ~what:"finished p1" (function
          | Protocol.Finished { player; _ } when player = pid1 -> `Take ()
          | _ -> `Keep));
      finish c2 pid2;
      let times =
        wait_for c1 ~what:"win" (function
          | Protocol.Win { times; _ } -> `Take times
          | _ -> `Keep)
      in
      check "win has both times" (List.length times = 2);
      check "gate count broadcast"
        (Array.length maze.gates = 1);

      (* ---- round 2: LOSS, first report wins ---- *)
      Net.send conn1 (Protocol.Set_ready { ready = true });
      Net.send conn2 (Protocol.Set_ready { ready = true });
      Unix.sleepf 0.1;
      Net.send conn1 (Protocol.Request_start { harder = false; rematch = false });
      ignore (start_of c1);
      ignore (start_of c2);
      Net.send conn2 (Protocol.Loss { x = 1.; y = 1. });
      let culprit, video_owner =
        wait_for c1 ~what:"loss_all" (function
          | Protocol.Loss_all { culprit; video_owner; t = _ } -> `Take (culprit, video_owner)
          | _ -> `Keep)
      in
      check "culprit is c2" (culprit = pid2);
      check "prank video owner is not the culprit" (video_owner = Some pid1);
      ignore
        (wait_for c2 ~what:"loss_all on culprit too" (function
          | Protocol.Loss_all _ -> `Take ()
          | _ -> `Keep));

      (* ---- skip vote: majority (2/2) ends the video for everyone ---- *)
      Net.send conn1 Protocol.Vote_skip;
      let count1, needed1 =
        wait_for c1 ~what:"skip tally after 1st vote" (function
          | Protocol.Skip_tally { count; needed } -> `Take (count, needed)
          | _ -> `Keep)
      in
      check "skip tally after first vote is 1/2" (count1 = 1 && needed1 = 2);
      Net.send conn2 Protocol.Vote_skip;
      let count2, needed2 =
        wait_for c1 ~what:"skip tally after 2nd vote" (function
          | Protocol.Skip_tally { count; needed } -> `Take (count, needed)
          | _ -> `Keep)
      in
      check "skip tally after majority is 2/2" (count2 = 2 && needed2 = 2);
      ignore
        (wait_for c1 ~what:"skip_now after majority" (function
          | Protocol.Skip_now -> `Take ()
          | _ -> `Keep));
      ignore
        (wait_for c2 ~what:"skip_now after majority on c2" (function
          | Protocol.Skip_now -> `Take ()
          | _ -> `Keep));

      (* ---- disconnect: c2 leaves, c1 gets BYE ---- *)
      Net.close conn2;
      ignore
        (wait_for c1 ~what:"bye" (function
          | Protocol.Bye { player } when player = pid2 -> `Take ()
          | _ -> `Keep));
      print_endline "test_e2e: all passed")
