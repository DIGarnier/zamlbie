open Eio.Std

open struct
  (* A log that can't be written, such as on a full disk, must not stop the server. *)
  let print_line channel line =
    try Printf.fprintf channel "%s\n%!" line with
    | Sys_error _ -> ()
  ;;

  let log fmt = Printf.ksprintf (print_line stdout) fmt
  let log_error fmt = Printf.ksprintf (print_line stderr) fmt

  let sha1 s = Digestif.SHA1.(digest_string s |> to_raw_string)

  (* Player commands are tiny. *)
  let max_message_size = 4096
  let max_body_size = 65536L

  (* A client this slow to take a message, close, or send a request, is given up
     on. *)
  let stall_timeout = 30.
  let close_timeout = 5.
  let body_timeout = 10.
  let idle_timeout = 30.

  (* The updates per second one domain sends before another one is started: a quarter of
     what it can do on a fast machine, as games that share one must also not wait for
     each other. *)
  let enough_load = 12_000

  exception Unresponsive_client

  (* Shows the match to the player and passes their commands on, until the match
     is over, they leave, or their connection closes. *)
  let play ~clock ~wsd ~frames seat =
    let sent = ref 0
    and sending = ref false in
    let send event =
      Ws.Frames.send wsd (Protocol.encode event);
      (* Waiting here is what makes a slow client skip views (see
         [Match.Seat.next_screen]) instead of piling them up. *)
      sending := true;
      Ws.Frames.flush wsd;
      sending := false;
      incr sent
    in
    (* Ends the session if a send takes too long, or if the client vanished without a
       word: between one and two times [stall_timeout]. A single fiber watches over all
       sends, as a timeout for each would cost more than sending. *)
    let rec watch_for_stall previously_in_flight =
      Eio.Time.Mono.sleep clock stall_timeout;
      let in_flight = if !sending then Some !sent else None in
      let is_stuck = Option.is_some in_flight && in_flight = previously_in_flight in
      if is_stuck || not (Ws.Frames.check_alive frames wsd) then raise Unresponsive_client;
      watch_for_stall in_flight
    in
    let rec show_screens () =
      match Match.Seat.next_screen seat with
      | View view ->
        send (Update view);
        show_screens ()
      | Game_over winner -> send (Game_over winner)
      | Aborted -> ()
    in
    let rec handle_commands () =
      match Ws.Frames.next frames with
      | Closed -> ()
      | Message text ->
        (match Protocol.decode_command text with
         | Some (Move move) ->
           Match.Seat.move seat move;
           handle_commands ()
         | Some Quit -> ()
         | None ->
           log_error "ignoring a malformed message from player %d" (Match.Seat.id seat);
           handle_commands ())
    in
    let send_events () =
      send (Joined (Match.Seat.id seat));
      show_screens ()
    in
    Fiber.any [ send_events; handle_commands; (fun () -> watch_for_stall None) ]
  ;;

  let websocket_session ~clock ~wsd ~frames match_id =
    (match Match.with_seat match_id (play ~clock ~wsd ~frames) with
     | Ok () -> ()
     | Error refusal ->
       Ws.Frames.send wsd (Protocol.encode (Rejected (Match.refusal_to_string refusal))));
    Ws.Frames.send_close wsd;
    (* The connection ends when the client closes its side, at which point this
       fiber is cancelled. Until then, what the client still sends must be taken for
       its end to be noticed. *)
    let rec discard_messages () =
      match Ws.Frames.next frames with
      | Message _ -> discard_messages ()
      | Closed -> Fiber.await_cancel ()
    in
    Fiber.first discard_messages (fun () -> Eio.Time.Mono.sleep clock close_timeout);
    raise Unresponsive_client
  ;;

  (* Passes the whole body to [continue]. The connection is dropped if it takes too
     long to come. *)
  let read_body ~conn_sw ~clock reqd ~length continue =
    let received, resolve_received = Promise.create () in
    Fiber.fork_daemon ~sw:conn_sw (fun () ->
      Fiber.first
        (fun () -> Promise.await received)
        (fun () ->
          Eio.Time.Mono.sleep clock body_timeout;
          raise Unresponsive_client);
      `Stop_daemon);
    let body = Httpun.Reqd.request_body reqd in
    let buffer = Buffer.create length in
    let rec read () =
      Httpun.Body.Reader.schedule_read
        body
        ~on_eof:(fun () ->
          (* If the client left before sending everything, httpun has already
             answered, and a second answer would leave the connection stuck. *)
          if Buffer.length buffer = length
          then (
            Promise.resolve resolve_received ();
            continue (Buffer.contents buffer)))
        ~on_read:(fun data ~off ~len ->
          Buffer.add_string buffer (Bigstringaf.substring data ~off ~len);
          read ())
    in
    read ()
  ;;

  let respond reqd status response =
    let body = Message.string_of_http_response response in
    let headers =
      Httpun.Headers.of_list
        [ ("content-type", "application/json");
          ("content-length", string_of_int (String.length body))
        ]
    in
    Httpun.Reqd.respond_with_string reqd (Httpun.Response.create ~headers status) body
  ;;

  let create_game ~clock ~domains body =
    match Message.http_request_of_string body with
    | exception (Yojson.Json_error _ | Atdgen_runtime.Oj_run.Error _) ->
      Error (`Bad_request, "Malformed request")
    | `GetLobbies -> Error (`Bad_request, "Invalid request type for /create_game")
    | `CreateGame config ->
      (match Rules.validate config with
       | Error reason -> Error (`Bad_request, reason)
       | Ok rules ->
         let load = Rules.load rules in
         let home = Domains.choose_home domains ~load in
         let release () = Domains.release domains home ~load in
         (match Match.create ~home rules with
          | None ->
            release ();
            Error (`Service_unavailable, "Too many games, try again later")
          | Some game_match ->
            Domains.run domains home (fun () ->
              Fun.protect ~finally:release (fun () -> Match.run ~clock game_match));
            Ok (Match.id game_match)))
  ;;

  let join_target target =
    let prefix = "/join/" in
    if String.starts_with ~prefix target
    then (
      let from = String.length prefix in
      Some (String.sub target from (String.length target - from)))
    else None
  ;;

  (* What happened on a connection since it was last looked at. *)
  type activity =
    | Idle
    | Request
    | Websocket  (** For good. The session then watches over the client. *)

  let upgrade_to_websocket ~conn_sw ~clock ~activity reqd upgrade match_id =
    let upgrade_handler () =
      activity := Websocket;
      let frames = Ws.Frames.create ~max_message_size in
      let ws_connection =
        Httpun_ws.Server_connection.create_websocket (fun wsd ->
          (* A daemon of the connection's switch, so that the session, and with it
             the player's seat, can't outlive the connection however it ends. *)
          Fiber.fork_daemon ~sw:conn_sw (fun () ->
            websocket_session ~clock ~wsd ~frames match_id);
          Ws.Frames.handlers frames wsd)
      in
      upgrade (Gluten.make (module Httpun_ws.Server_connection) ws_connection)
    in
    match Httpun_ws.Handshake.respond_with_upgrade ~sha1 reqd upgrade_handler with
    | Ok () -> ()
    | Error error -> respond reqd `Bad_request (`HttpError error)
  ;;

  let request_handler
        ~conn_sw
        ~clock
        ~domains
        ~activity
        _client_addr
        { Gluten.Reqd.reqd; upgrade }
    =
    activity := Request;
    let request : Httpun.Request.t = Httpun.Reqd.request reqd in
    match (request.meth, request.target) with
    | `POST, "/create_game" ->
      (match Httpun.Request.body_length request with
       | `Fixed length when Int64.compare length max_body_size <= 0 ->
         read_body ~conn_sw ~clock reqd ~length:(Int64.to_int length) (fun body ->
           match create_game ~clock ~domains body with
           | Error (status, reason) -> respond reqd status (`HttpError reason)
           | Ok game_id ->
             log "created game %d" game_id;
             respond reqd `OK (`GameCreated game_id))
       | `Fixed _ -> respond reqd `Payload_too_large (`HttpError "Request too large")
       | `Chunked | `Error _ ->
         respond reqd `Length_required (`HttpError "Content-Length is required"))
    | `GET, "/lobbies" -> respond reqd `OK (`Lobbies (Match.lobbies ()))
    | `GET, target ->
      (match Option.map int_of_string_opt (join_target target) with
       | Some (Some match_id) ->
         upgrade_to_websocket ~conn_sw ~clock ~activity reqd upgrade match_id
       | Some None -> respond reqd `Bad_request (`HttpError "Invalid game id")
       | None -> respond reqd `Not_found (`HttpError "Not found"))
    | _ -> respond reqd `Not_found (`HttpError "Not found")
  ;;

  let error_handler _client_addr ?request:_ error start_response =
    let message =
      match error with
      | `Exn exn -> Printexc.to_string exn
      | (#Httpun.Status.client_error | #Httpun.Status.server_error) as status ->
        Httpun.Status.to_string status
    in
    let body = start_response Httpun.Headers.empty in
    Httpun.Body.Writer.write_string body message;
    Httpun.Body.Writer.close body
  ;;

  (* Answers the requests of a connection until it closes, on the current domain. *)
  let serve ~clock ~domains client_addr client_socket =
    Switch.run (fun conn_sw ->
      let activity = ref Idle in
      let rec watch_for_idleness () =
        Eio.Time.Mono.sleep clock idle_timeout;
        match !activity with
        | Websocket -> `Stop_daemon
        | Idle -> raise Unresponsive_client
        | Request ->
          activity := Idle;
          watch_for_idleness ()
      in
      Fiber.fork_daemon ~sw:conn_sw watch_for_idleness;
      Httpun_eio.Server.create_connection_handler
        ~request_handler:(request_handler ~conn_sw ~clock ~domains ~activity)
        ~error_handler
        ~sw:conn_sw
        client_addr
        client_socket)
  ;;

  (* The first line of what the client sent, without taking it: whoever serves the
     connection will read it again. *)
  let peek_first_line ~clock client_socket =
    let buffer = Bytes.create 64 in
    let length =
      Eio_unix.Fd.use_exn "peek" (Eio_unix.Net.fd client_socket) (fun fd ->
        Eio.Time.Timeout.run_exn (Eio.Time.Timeout.seconds clock idle_timeout) (fun () ->
          Eio_unix.await_readable fd);
        Unix.recv fd buffer 0 (Bytes.length buffer) [ MSG_PEEK ])
    in
    List.hd (String.split_on_char '\r' (Bytes.sub_string buffer 0 length))
  ;;

  (* The domain of the match a client is about to join. If their first request is another
     one, or comes in pieces, they are served right here, and can still join from here. *)
  let home_of_client ~clock client_socket =
    match String.split_on_char ' ' (peek_first_line ~clock client_socket) with
    | [ "GET"; target; _version ] ->
      Option.bind (join_target target) int_of_string_opt
      |> Fun.flip Option.bind Match.find
      |> Option.map Match.home
    | _ -> None
  ;;

  let connection_handler ~clock ~domains client_addr client_socket =
    (* Updates must leave at once, and those that can't must not pile up in the
       system's buffer, where it is too late to skip them. *)
    Eio.Net.setsockopt client_socket Eio.Net.Sockopt.TCP_NODELAY true;
    Eio.Net.setsockopt client_socket Eio.Net.Sockopt.SO_SNDBUF 16384;
    match home_of_client ~clock client_socket with
    | None | Some 0 -> serve ~clock ~domains client_addr client_socket
    | Some home ->
      (* From here on the other domain owns the connection, and closes it. *)
      Eio_unix.Fd.remove (Eio_unix.Net.fd client_socket)
      |> Option.iter (fun fd ->
        Domains.run domains home (fun () ->
          Switch.run (fun sw ->
            Eio_unix.Net.import_socket_stream ~sw ~close_unix:true fd
            |> serve ~clock ~domains client_addr)))
  ;;
end

(** Runs the server, forever. *)
let run () =
  (* As process 1 of a container, the default action of these would be ignored. *)
  List.iter
    (fun signal -> Sys.Safe.set_signal signal (Signal_handle (fun _ -> Unix._exit 0)))
    [ Sys.sigterm; Sys.sigint ];
  let port = Config.get_server_port () in
  let interface = Config.get_server_interface () in
  Eio_main.run
  @@ fun env ->
  Switch.run
  @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.mono_clock env in
  let domain_mgr = Eio.Stdenv.domain_mgr env in
  let count = Config.get_domain_count () in
  log "Starting server on %s:%d (up to %d domain(s))" interface port count;
  let listen_address =
    `Tcp (Eio_unix.Net.Ipaddr.of_unix (Unix.inet_addr_of_string interface), port)
  in
  let listening_socket =
    Eio.Net.listen ~reuse_addr:true ~backlog:64 ~sw net listen_address
  in
  let on_error what exn = log_error "%s error: %s" what (Printexc.to_string exn) in
  let domains =
    Domains.create
      ~sw
      ~domain_mgr
      ~clock
      ~count
      ~enough:enough_load
      ~on_crash:(on_error "match or connection")
      ()
  in
  (* This domain takes all the connections and passes them on to the home of the match they
     join. *)
  let rec accept_loop () =
    (try
       Eio.Net.accept_fork
         listening_socket
         ~sw
         ~on_error:(on_error "connection")
         (fun client_socket client_addr ->
           connection_handler ~clock ~domains client_addr client_socket)
     with
     | (Eio.Io _ | Unix.Unix_error _) as exn ->
       (* Such as running out of file descriptors: wait for some to be freed. *)
       log_error "cannot accept connections: %s" (Printexc.to_string exn);
       Eio.Time.Mono.sleep clock 0.1);
    accept_loop ()
  in
  accept_loop ()
;;
