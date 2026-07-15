(* URL-upload path: is_url / url_filename are pure; fetch_url is exercised
   against a throwaway localhost HTTP server (python3 http.server). *)

let ok name = Printf.printf "ok - %s\n%!" name

let () =
  assert (Steady.Prank.is_url "https://example.com/a.mp4");
  assert (Steady.Prank.is_url "HTTP://EXAMPLE.COM/A.MP4");
  assert (not (Steady.Prank.is_url "/home/me/a.mp4"));
  assert (not (Steady.Prank.is_url "assets/fallback.png"));
  ok "is_url"

let () =
  assert (Steady.Prank.url_filename "https://x.io/v/clip.mp4?token=a/b&x=1" = "clip.mp4");
  assert (Steady.Prank.url_filename "https://x.io/we%20ird.webm" = "we_20ird.webm");
  assert (Steady.Prank.url_filename "https://x.io/" = "x.io") (* Filename.basename drops the trailing / *);
  ok "url_filename"

(* fetch_url end-to-end on localhost: serve a fake mp4, download it, and check
   the bytes survived and validate accepts the result. *)
let () =
  let dir = Filename.temp_file "steady-urltest" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let body = "fake-mp4-bytes-" ^ String.make 1000 'x' in
  let oc = open_out_bin (Filename.concat dir "clip.mp4") in
  output_string oc body;
  close_out oc;
  let port = 8917 in
  let srv =
    Unix.create_process "python3"
      [| "python3"; "-m"; "http.server"; string_of_int port; "-d"; dir; "-b"; "127.0.0.1" |]
      Unix.stdin Unix.stdout Unix.stderr
  in
  Unix.sleepf 0.8; (* let the server bind *)
  Fun.protect
    ~finally:(fun () ->
      Unix.kill srv Sys.sigkill;
      ignore (Unix.waitpid [] srv))
    (fun () ->
      let url = Printf.sprintf "http://127.0.0.1:%d/clip.mp4?cache=no" port in
      (match Steady.Prank.fetch_url url with
      | Error e -> failwith ("fetch_url failed: " ^ e)
      | Ok path ->
        assert (Steady.Prank.read_file path = body);
        (match Steady.Prank.validate path with
        | Ok size -> assert (size = String.length body)
        | Error e -> failwith ("validate rejected download: " ^ e)));
      ok "fetch_url round-trip";
      (match Steady.Prank.fetch_url (Printf.sprintf "http://127.0.0.1:%d/nope.mp4" port) with
      | Error _ -> ()
      | Ok _ -> failwith "404 should not fetch");
      ok "fetch_url 404 -> Error")

let () = print_endline "test_prank: all passed"
