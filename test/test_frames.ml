(* Drives the websocket state machine with raw bytes, without any socket. *)

module Connection = Httpun_ws.Server_connection

let check name condition = if not condition then failwith ("check failed: " ^ name)

type frame =
  { opcode : int;
    fin : bool;
    payload : string
  }

let text ?(fin = true) payload = { opcode = 1; fin; payload }
let continuation ~fin payload = { opcode = 0; fin; payload }

(* A frame as a client sends it, masked with zeros. *)
let encode { opcode; fin; payload } =
  let buffer = Buffer.create 64 in
  let len = String.length payload in
  Buffer.add_uint8 buffer ((if fin then 0x80 else 0) lor opcode);
  if len < 126
  then Buffer.add_uint8 buffer (0x80 lor len)
  else (
    Buffer.add_uint8 buffer (0x80 lor 126);
    Buffer.add_uint16_be buffer len);
  Buffer.add_string buffer "\000\000\000\000";
  Buffer.add_string buffer payload;
  Buffer.contents buffer
;;

(* Feeds the bytes in chunks, like the I/O loop would, and returns the messages
   received and the bytes sent in reply. *)
let run ?(chunk = max_int) bytes =
  let frames = Ws.Frames.create ~max_message_size:1000 in
  let connection = Connection.create_websocket (Ws.Frames.handlers frames) in
  let sent = Buffer.create 64 in
  let rec flush () =
    match Connection.next_write_operation connection with
    | `Write iovecs ->
      List.iter
        (fun { Httpun.IOVec.buffer; off; len } ->
          Buffer.add_string sent (Bigstringaf.substring buffer ~off ~len))
        iovecs;
      let len = Httpun.IOVec.lengthv iovecs in
      Connection.report_write_result connection (`Ok len);
      flush ()
    | `Yield | `Close _ -> ()
  in
  let rec feed pending rest =
    flush ();
    match Connection.next_read_operation connection with
    | `Close -> ()
    | `Yield -> failwith "the connection is blocked"
    | `Read ->
      let taken = min chunk (String.length rest) in
      let input = pending ^ String.sub rest 0 taken in
      let rest = String.sub rest taken (String.length rest - taken) in
      let len = String.length input in
      let data = Bigstringaf.of_string ~off:0 ~len input in
      if taken = 0
      then (
        ignore (Connection.read_eof connection data ~off:0 ~len : int);
        match Connection.next_read_operation connection with
        | `Close -> ()
        | `Read | `Yield -> failwith "the connection outlives its end")
      else (
        let consumed = Connection.read connection data ~off:0 ~len in
        feed (String.sub input consumed (len - consumed)) rest)
  in
  feed "" bytes;
  flush ();
  (* What whoever runs the connection does at its end. *)
  Ws.Frames.close frames;
  Ws.Frames.close frames;
  let rec messages acc =
    match Ws.Frames.next frames with
    | Message message -> messages (message :: acc)
    | Closed -> List.rev acc
  in
  (messages [], Buffer.contents sent)
;;

let contains text part =
  let n = String.length part in
  let rec go i = i + n <= String.length text && (String.sub text i n = part || go (i + 1)) in
  go 0
;;

let close_frame = { opcode = 8; fin = true; payload = "\003\232" }
let ping payload = { opcode = 9; fin = true; payload }

let expect ?reply name ?truncate frames expected =
  let bytes = String.concat "" (List.map encode frames) in
  let bytes =
    match truncate with
    | None -> bytes
    | Some n -> String.sub bytes 0 (String.length bytes - n)
  in
  List.iter
    (fun chunk ->
      let name = Printf.sprintf "%s, %d bytes at a time" name chunk in
      let messages, sent =
        try run ~chunk bytes with
        | Failure reason -> failwith (name ^ ": " ^ reason)
      in
      check name (messages = expected);
      Option.iter (fun reply -> check (name ^ " (reply)") (contains sent reply)) reply)
    [ 1; 3; 7; 100_000 ]
;;

(* Messages that arrive together must all be handled before the next read, which
   may have to wait for as long as the peer has nothing to add. *)
let check_all_at_once () =
  let frames = Ws.Frames.create ~max_message_size:1000 in
  let connection = Connection.create_websocket (Ws.Frames.handlers frames) in
  let bytes = String.concat "" (List.map encode [ text "a"; text "b"; text "c" ]) in
  let len = String.length bytes in
  let data = Bigstringaf.of_string ~off:0 ~len bytes in
  check "read" (Connection.next_read_operation connection = `Read);
  check "consumed" (Connection.read connection data ~off:0 ~len = len);
  check "read more" (Connection.next_read_operation connection = `Read);
  Ws.Frames.close frames;
  List.iter
    (fun expected ->
      check
        ("all at once: " ^ expected)
        (Ws.Frames.next frames = Message expected))
    [ "a"; "b"; "c" ]
;;

(* A length that doesn't fit is refused rather than read as a negative number. *)
let huge_length = "\129\255\255\255\255\255\255\255\255\255\000\000\000\000xxxx"

let check_close_twice () =
  let wsd = ref None in
  let frames = Ws.Frames.create ~max_message_size:1000 in
  let connection =
    Connection.create_websocket (fun w ->
      wsd := Some w;
      Ws.Frames.handlers frames w)
  in
  let wsd = Option.get !wsd in
  Httpun_ws.Wsd.close ~code:`Normal_closure wsd;
  Httpun_ws.Wsd.close ~code:`Normal_closure wsd;
  Connection.report_exn connection Exit;
  Connection.report_exn connection Exit
;;

(* The server's side of an upgrade, for a client that sends frames right after its
   request instead of waiting for the answer. *)
let test_upgrade ~answer_sent =
  let module Http = Httpun.Server_connection in
  let upgraded = ref false in
  let http =
    Http.create (fun reqd ->
      Httpun.Reqd.respond_with_upgrade reqd Httpun.Headers.empty (fun () ->
        upgraded := true))
  in
  let feed text =
    let len = String.length text in
    ignore (Http.read http (Bigstringaf.of_string ~off:0 ~len text) ~off:0 ~len : int)
  in
  feed "GET /join/0 HTTP/1.1\r\nHost: h\r\nConnection: Upgrade\r\n\r\n\x81\x81early";
  let woken = ref false in
  (match Http.next_read_operation http with
   | `Yield -> Http.yield_reader http (fun () -> woken := true)
   | `Read | `Close -> failwith "frames would be read as HTTP");
  (match Http.next_write_operation http with
   | `Write iovecs ->
     if answer_sent
     then Http.report_write_result http (`Ok (Httpun.IOVec.lengthv iovecs))
     else Http.report_exn http End_of_file
   | `Yield | `Close _ -> failwith "no answer to the upgrade request");
  if !upgraded <> answer_sent then failwith "upgraded without an answer, or not at all";
  if not answer_sent
  then (
    if not !woken then failwith "the reader sleeps forever";
    match Http.next_read_operation http with
    | `Close -> ()
    | `Read | `Yield -> failwith "the connection stays open")
;;

(* The messages of a server, unmasked and never fragmented. *)
let rec parse bytes at =
  if at = String.length bytes
  then []
  else (
    check "header" (bytes.[at] = '\x82');
    let len, at =
      match Char.code bytes.[at + 1] with
      | 126 -> (String.get_uint16_be bytes (at + 2), at + 4)
      | len ->
        check "short" (len < 126);
        (len, at + 2)
    in
    String.sub bytes at len :: parse bytes (at + len))
;;

let size_of_frame message =
  let len = String.length message in
  if len < 126 then len + 2 else len + 4
;;

(* With little room. Much less at the receiving end, and TCP waits for a while to see if
   there will be more. *)
let tcp_pair () =
  let listener = Unix.socket PF_INET SOCK_STREAM 0 in
  Unix.setsockopt_int listener SO_RCVBUF 4096;
  Unix.bind listener (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen listener 1;
  let ours = Unix.socket PF_INET SOCK_STREAM 0 in
  Unix.setsockopt_int ours SO_SNDBUF 1;
  Unix.connect ours (Unix.getsockname listener);
  let theirs, _ = Unix.accept listener in
  Unix.close listener;
  (ours, theirs)
;;

(* Sends messages both ways, straight to a socket and through the connection, while both the
   connection and the reader make progress by bits. Everything said to be sent must
   arrive whole and in order. *)
let test_send_now () =
  let split = ref 0
  and refused = ref 0
  and sent_now = ref 0 in
  for seed = 1 to 300 do
    let rng = Random.State.make [| seed |] in
    let int n = Random.State.int rng n in
    let ours, theirs = tcp_pair () in
    Unix.set_nonblock ours;
    Unix.set_nonblock theirs;
    let wsd = ref None in
    let connection =
      Connection.create_websocket (fun it ->
        wsd := Some it;
        Ws.Frames.handlers (Ws.Frames.create ~max_message_size:1000) it)
    in
    let wsd = Option.get !wsd in
    let expected = ref []
    and received = Buffer.create 1000 in
    let read_some size =
      let bytes = Bytes.create size in
      match Unix.read theirs bytes 0 size with
      | n ->
        Buffer.add_subbytes received bytes 0 n;
        n > 0
      | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> false
    in
    (* As the I/O loop would, but at most [limit] bytes. *)
    let write_some limit =
      match Connection.next_write_operation connection with
      | `Write ({ Httpun.IOVec.buffer; off; len } :: _) ->
        let bytes = Bigstringaf.substring buffer ~off ~len:(min len limit) in
        (match Unix.write_substring ours bytes 0 (String.length bytes) with
         | n ->
           Connection.report_write_result connection (`Ok n);
           true
         | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> false)
      | `Write [] | `Yield | `Close _ -> false
    in
    for i = 1 to 100 do
      match int 6 with
      | 0 | 1 | 2 ->
        let message = String.init (1 + int 1500) (fun at -> Char.chr ((i + at) land 255)) in
        let len = String.length message in
        let was_idle = Httpun_ws.Wsd.is_idle wsd in
        let bytes = Bytes.of_string ("....." ^ message) in
        if Ws.Frames.send_now ours wsd bytes ~off:5 ~len
        then (
          incr sent_now;
          check "in its turn" was_idle;
          if not (Httpun_ws.Wsd.is_idle wsd) then incr split;
          expected := message :: !expected)
        else (
          incr refused;
          if int 2 = 0
          then (
            Ws.Frames.send wsd message;
            expected := message :: !expected))
      | 3 -> ignore (read_some (1 + int 5000) : bool)
      | _ -> ignore (write_some (1 + int 2000) : bool)
    done;
    let total = List.fold_left (fun sum m -> sum + size_of_frame m) 0 !expected in
    let deadline = Unix.gettimeofday () +. 5. in
    while Buffer.length received < total && Unix.gettimeofday () < deadline do
      if not (write_some max_int || read_some 5000)
      then ignore (Unix.select [ theirs ] [] [] 0.01 : _ * _ * _)
    done;
    check
      "all arrived, in order"
      (parse (Buffer.contents received) 0 = List.rev !expected);
    (* Nobody is there any more. *)
    Unix.close theirs;
    let rec is_noticed tries =
      tries > 0
      && ((not (Ws.Frames.send_now ours wsd (Bytes.create 20) ~off:5 ~len:10))
          || is_noticed (tries - 1))
    in
    check "gone" (is_noticed 100);
    Unix.close ours
  done;
  check "all was explored" (!split > 100 && !refused > 100 && !sent_now > 1000)
;;

let () =
  test_upgrade ~answer_sent:true;
  test_upgrade ~answer_sent:false;
  Eio_main.run
  @@ fun _env ->
  expect "nothing" [] [];
  expect "whole messages" [ text "one"; text "two" ] [ "one"; "two" ];
  expect "empty message" [ text ""; text "x" ] [ ""; "x" ];
  expect
    "fragments"
    [ text ~fin:false "a"; continuation ~fin:false "b"; continuation ~fin:true "c" ]
    [ "abc" ];
  expect
    "ping between fragments"
    ~reply:"\138\004beep"
    [ text ~fin:false "a"; ping "beep"; continuation ~fin:true "b"; text "c" ]
    [ "ab"; "c" ];
  expect "large ping" ~reply:"\003\234" [ text "a"; ping (String.make 126 'x'); text "b" ] [ "a" ];
  expect
    "ping in pieces"
    ~reply:"\003\234"
    [ { (ping "x") with fin = false }; continuation ~fin:true "y" ]
    [];
  (* Pings received together get a single answer, to the last one or two. *)
  (let pings = List.init 1000 (fun i -> encode (ping (string_of_int i))) in
   let messages, sent = run (String.concat "" pings ^ encode (text "x")) in
   check "ping flood" (messages = [ "x" ] && contains sent "\138\003999");
   (* Two answers, and maybe a closing frame. *)
   check "ping flood (replies)" (String.length sent <= 3 + 5 + 4));
  expect "empty ping" ~reply:"\138\000" [ ping ""; text "x" ] [ "x" ];
  expect "pong" [ { opcode = 10; fin = true; payload = "x" }; text "y" ] [ "y" ];
  expect "message then close" ~reply:"\136" [ text "bye"; close_frame ] [ "bye" ];
  expect "nothing after a close" [ close_frame; text "late" ] [];
  expect "cut inside a message" ~truncate:2 [ text "one"; text "two" ] [ "one" ];
  (* The parser once retried an incomplete header forever. *)
  expect "cut inside a header" ~truncate:4 [ text "one"; text "" ] [ "one" ];
  expect "cut after a byte" ~truncate:5 [ text "one"; text "" ] [ "one" ];
  expect "cut between fragments" [ text ~fin:false "a" ] [];
  let many = List.init 50 string_of_int in
  expect "many at once" (List.map text many) many;
  check_all_at_once ();
  check_close_twice ();
  expect "stray continuation" ~reply:"\003\234" [ continuation ~fin:true "a"; text "b" ] [];
  expect "interrupted message" ~reply:"\003\234" [ text ~fin:false "a"; text "b" ] [];
  expect "largest message" [ text (String.make 1000 'x') ] [ String.make 1000 'x' ];
  expect
    "too large"
    ~reply:"\003\241"
    [ text "ok"; text (String.make 1001 'x'); text "after" ]
    [ "ok" ];
  check "huge" (fst (run huge_length) = []);
  expect
    "too large in total"
    ~reply:"\003\241"
    [ text ~fin:false (String.make 600 'x'); continuation ~fin:true (String.make 600 'x') ]
    [];
  test_send_now ();
  print_endline "frames: all checks passed"
;;
