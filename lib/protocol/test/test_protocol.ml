open! Core
open Knot_protocol

let%expect_test "client messages roundtrip the wire" =
  let messages : Protocol.Client_to_server.t list =
    [ Create_room { name = "Hansel" }
    ; Join_room { code = "MAZE"; name = "" }
    ; Start_game
    ; Set_classic { enabled = false }
    ; Set_start_level { level = 10 }
    ; Set_expected_pals { count = 2 }
    ; Position { x = 123.4; y = 56.7 }
    ; Window_left
    ; Return_to_lobby
    ]
  in
  List.iter messages ~f:(fun message ->
    let wire = Protocol.Client_to_server.to_wire message in
    let reparsed = Or_error.ok_exn (Protocol.Client_to_server.of_wire wire) in
    let stable = String.equal wire (Protocol.Client_to_server.to_wire reparsed) in
    print_endline [%string "%{wire} roundtrip %{stable#Bool}"]);
  [%expect {|
    (Create_room(name Hansel)) roundtrip true
    (Join_room(code MAZE)(name"")) roundtrip true
    Start_game roundtrip true
    (Set_classic(enabled false)) roundtrip true
    (Set_start_level(level 10)) roundtrip true
    (Set_expected_pals(count 2)) roundtrip true
    (Position(x 123.4)(y 56.7)) roundtrip true
    Window_left roundtrip true
    Return_to_lobby roundtrip true
    |}]

let%expect_test "server messages roundtrip the wire" =
  let messages : Protocol.Server_to_client.t list =
    [ Joined { code = "KNOT"; you = 0 }
    ; Room_state
        { players =
            [ { slot = 0; name = "You"; has_clip = true; clip_version = 2 }
            ; { slot = 3; name = "Mo"; has_clip = false; clip_version = 0 }
            ]
        ; host = Some 0
        ; classic_enabled = true
        ; start_level = 1
        ; expected_pals = 4
        ; runner = Some 3
        ; plate_owners = [ Some 0; None; None ]
        ; note = Some "Mo wandered in"
        }
    ; Level_started { level = 5 }
    ; Tick
        { pals = [ { slot = 0; x = 450.; y = 580.5; is_live = true } ]
        ; armed = [ true; false; false ]
        }
    ; Plate_armed { index = 1; by = 2 }
    ; Exit_unlocked
    ; Failed { by = 1; cause = Bumped { other_slot = 2 } }
    ; Failed { by = 0; cause = Classic_pinch }
    ; Level_cleared { level = 9 }
    ; Game_won { fail_count = 13 }
    ; Error_message { message = "the room is full" }
    ]
  in
  List.iter messages ~f:(fun message ->
    let wire = Protocol.Server_to_client.to_wire message in
    let reparsed = Or_error.ok_exn (Protocol.Server_to_client.of_wire wire) in
    let stable = String.equal wire (Protocol.Server_to_client.to_wire reparsed) in
    print_endline [%string "%{wire} roundtrip %{stable#Bool}"]);
  [%expect {|
    (Joined(code KNOT)(you 0)) roundtrip true
    (Room_state((players(((slot 0)(name You)(has_clip true)(clip_version 2))((slot 3)(name Mo)(has_clip false)(clip_version 0))))(host(0))(classic_enabled true)(start_level 1)(expected_pals 4)(runner(3))(plate_owners((0)()()))(note("Mo wandered in")))) roundtrip true
    (Level_started(level 5)) roundtrip true
    (Tick(pals(((slot 0)(x 450)(y 580.5)(is_live true))))(armed(true false false))) roundtrip true
    (Plate_armed(index 1)(by 2)) roundtrip true
    Exit_unlocked roundtrip true
    (Failed(by 1)(cause(Bumped(other_slot 2)))) roundtrip true
    (Failed(by 0)(cause Classic_pinch)) roundtrip true
    (Level_cleared(level 9)) roundtrip true
    (Game_won(fail_count 13)) roundtrip true
    (Error_message(message"the room is full")) roundtrip true
    |}]

let%expect_test "garbage from the network is an error, not an exception" =
  List.iter [ "), oops"; "(Position (x nan_garbage))"; "" ] ~f:(fun wire ->
    print_s
      [%sexp (Protocol.Client_to_server.of_wire wire |> Or_error.is_ok : bool)]);
  [%expect {|
    false
    false
    false
    |}]
