(* Non-blocking, line-framed TCP connection used by both client and server.
   Designed to be drained from inside the Graphics poll loop: recv/send never
   block; partial lines and partial writes are buffered. *)

type conn = {
  fd : Unix.file_descr;
  inbuf : Buffer.t; (* bytes received but not yet terminated by '\n' *)
  mutable outbuf : string; (* bytes queued but not yet written *)
  mutable closed : bool;
  mutable last_recv : float; (* wall clock of last received byte (liveness) *)
}

let of_fd fd =
  Unix.set_nonblock fd;
  (try Unix.setsockopt fd Unix.TCP_NODELAY true with _ -> ());
  { fd; inbuf = Buffer.create 4096; outbuf = ""; closed = false; last_recv = Unix.gettimeofday () }

let connect ~host ~port =
  let addr =
    try (Unix.gethostbyname host).h_addr_list.(0)
    with Not_found -> Unix.inet_addr_of_string host
  in
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (addr, port));
  of_fd fd

let close c =
  if not c.closed then begin
    c.closed <- true;
    try Unix.close c.fd with _ -> ()
  end

(* Try to push queued bytes out; keeps the remainder on EWOULDBLOCK. *)
let flush c =
  if (not c.closed) && String.length c.outbuf > 0 then begin
    try
      let n = Unix.write_substring c.fd c.outbuf 0 (String.length c.outbuf) in
      c.outbuf <- String.sub c.outbuf n (String.length c.outbuf - n)
    with
    | Unix.Unix_error ((Unix.EWOULDBLOCK | Unix.EAGAIN | Unix.EINTR), _, _) -> ()
    | Unix.Unix_error _ -> close c
  end

let send_line c line =
  if not c.closed then begin
    c.outbuf <- c.outbuf ^ line ^ "\n";
    flush c
  end

let send c msg = send_line c (Protocol.encode msg)

(* Drain everything available right now; returns complete decoded messages.
   Undecodable lines are skipped (protocol is line-delimited, so one bad line
   can't poison the stream). Sets [closed] on EOF or error. *)
let recv c =
  if c.closed then []
  else begin
    let chunk = Bytes.create 65536 in
    let continue = ref true in
    while !continue do
      match Unix.read c.fd chunk 0 (Bytes.length chunk) with
      | 0 ->
        close c;
        continue := false
      | n ->
        Buffer.add_subbytes c.inbuf chunk 0 n;
        c.last_recv <- Unix.gettimeofday ()
      | exception Unix.Unix_error ((Unix.EWOULDBLOCK | Unix.EAGAIN | Unix.EINTR), _, _) ->
        continue := false
      | exception Unix.Unix_error _ ->
        close c;
        continue := false
    done;
    let data = Buffer.contents c.inbuf in
    Buffer.clear c.inbuf;
    let parts = String.split_on_char '\n' data in
    let rec take acc = function
      | [] -> (List.rev acc, "")
      | [ last ] -> (List.rev acc, last)
      | line :: rest -> take (line :: acc) rest
    in
    let lines, partial = take [] parts in
    Buffer.add_string c.inbuf partial;
    List.filter_map
      (fun line -> if line = "" then None else try Some (Protocol.decode line) with _ -> None)
      lines
  end

let silent_for c = Unix.gettimeofday () -. c.last_recv
