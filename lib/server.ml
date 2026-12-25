open Eio.Std

open struct
  let log fmt = Printf.printf (fmt ^^ "\n%!")
  let log_error fmt = Printf.eprintf (fmt ^^ "\n%!")

  (* Runs match orchestrators on a dedicated pool of domains, so game loops
     never compete with connection handling and many matches can tick in
     parallel. Each worker domain forks a fiber per match; matches spend most
     of their time sleeping between ticks, so a domain can host many. *)
  module Match_runner = struct
    type t = (unit -> unit) Eio.Stream.t

    let create ~sw ~domain_mgr domains =
      let jobs : t = Eio.Stream.create 32 in
      for _ = 1 to domains do
        Fiber.fork_daemon ~sw (fun () ->
          Eio.Domain_manager.run domain_mgr (fun () ->
            Switch.run (fun match_sw ->
              let rec worker () =
                let job = Eio.Stream.take jobs in
                Fiber.fork ~sw:match_sw (fun () ->
                  (* A match that crashes must not take the others down. *)
                  try job () with
                  | Eio.Cancel.Cancelled _ as exn -> raise exn
                  | exn -> log_error "match orchestrator crashed: %s" (Printexc.to_string exn));
                worker ()
              in
              worker ())))
      done;
      jobs
    ;;

    let spawn t job = Eio.Stream.add t job
  end

  let sha1 s = Digestif.SHA1.(digest_string s |> to_raw_string)

  (* Player commands are tiny. *)
  let max_message_size = 4096
  let max_body_size = 65536L

  (* A client this slow to take a message, close, or send a request, is given up
     on. *)
  let stall_timeout = 30.
  let close_timeout = 5.
  let body_timeout = 10.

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
       word: between one and two times [stall_timeout]. A single fiber watches over all sends, as a timeout for each
       would cost more than sending. *)
    let rec watch_for_stall previously_sent =
      Eio.Time.Mono.sleep clock stall_timeout;
      if (!sending && !sent = previously_sent) || not (Ws.Frames.check_alive frames wsd)
      then raise Unresponsive_client;
      watch_for_stall !sent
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
    Fiber.any [ send_events; handle_commands; (fun () -> watch_for_stall !sent) ]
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

  let create_game ~clock ~runner body =
    match Message.http_request_of_string body with
    | exception (Yojson.Json_error _ | Atdgen_runtime.Oj_run.Error _) ->
      Error "Malformed request"
    | `GetLobbies -> Error "Invalid request type for /create_game"
    | `CreateGame config ->
      Rules.validate config
      |> Result.map (fun rules ->
        let game_match = Match.create rules in
        Match_runner.spawn runner (fun () -> Match.run ~clock game_match);
        Match.id game_match)
  ;;

  let join_target target =
    let prefix = "/join/" in
    if String.starts_with ~prefix target
    then (
      let from = String.length prefix in
      Some (String.sub target from (String.length target - from)))
    else None
  ;;

  let upgrade_to_websocket ~conn_sw ~clock reqd upgrade match_id =
    let upgrade_handler () =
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

  let request_handler ~conn_sw ~clock ~runner _client_addr { Gluten.Reqd.reqd; upgrade } =
    let request : Httpun.Request.t = Httpun.Reqd.request reqd in
    match (request.meth, request.target) with
    | `POST, "/create_game" ->
      (match Httpun.Request.body_length request with
       | `Fixed length when Int64.compare length max_body_size <= 0 ->
         read_body ~conn_sw ~clock reqd ~length:(Int64.to_int length) (fun body ->
           match create_game ~clock ~runner body with
           | Error reason -> respond reqd `Bad_request (`HttpError reason)
           | Ok game_id ->
             log "created game %d" game_id;
             respond reqd `OK (`GameCreated game_id))
       | `Fixed _ -> respond reqd `Payload_too_large (`HttpError "Request too large")
       | `Chunked | `Error _ ->
         respond reqd `Length_required (`HttpError "Content-Length is required"))
    | `GET, "/lobbies" -> respond reqd `OK (`Lobbies (Match.lobbies ()))
    | `GET, target ->
      (match Option.map int_of_string_opt (join_target target) with
       | Some (Some match_id) -> upgrade_to_websocket ~conn_sw ~clock reqd upgrade match_id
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

  let connection_handler ~clock ~runner client_addr client_socket =
    (* Updates must leave at once, and those that can't must not pile up in the
       system's buffer, where it is too late to skip them. *)
    Eio.Net.setsockopt client_socket Eio.Net.Sockopt.TCP_NODELAY true;
    Eio.Net.setsockopt client_socket Eio.Net.Sockopt.SO_SNDBUF 16384;
    Switch.run (fun conn_sw ->
      Httpun_eio.Server.create_connection_handler
        ~request_handler:(request_handler ~conn_sw ~clock ~runner)
        ~error_handler
        ~sw:conn_sw
        client_addr
        client_socket)
  ;;
end

(** Runs the server, forever. *)
let run () =
  let port = Config.get_server_port () in
  let interface = Config.get_server_interface () in
  Eio_main.run
  @@ fun env ->
  Switch.run
  @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.mono_clock env in
  let domain_mgr = Eio.Stdenv.domain_mgr env in
  (* Split the available cores between game loops and connection handling;
     the main domain always runs an accept loop, extra domains add more. *)
  let total_domains = Domain.recommended_domain_count () in
  let match_domains = Int.max 1 (total_domains / 2) in
  let extra_accept_domains = Int.max 0 (total_domains - 1 - match_domains) in
  log
    "Starting server on %s:%d (%d match domain(s), %d accept domain(s))"
    interface
    port
    match_domains
    (extra_accept_domains + 1);
  let listen_address =
    `Tcp (Eio_unix.Net.Ipaddr.of_unix (Unix.inet_addr_of_string interface), port)
  in
  let listening_socket =
    Eio.Net.listen ~reuse_addr:true ~backlog:64 ~sw net listen_address
  in
  let runner = Match_runner.create ~sw ~domain_mgr match_domains in
  let accept_loop () =
    Switch.run
    @@ fun accept_sw ->
    let rec loop () =
      (try
         Eio.Net.accept_fork
           listening_socket
           ~sw:accept_sw
           ~on_error:(fun exn ->
             log_error "connection error: %s" (Printexc.to_string exn))
           (fun client_socket client_addr ->
             connection_handler ~clock ~runner client_addr client_socket)
       with
       | (Eio.Io _ | Unix.Unix_error _) as exn ->
         (* Such as running out of file descriptors: wait for some to be freed. *)
         log_error "cannot accept connections: %s" (Printexc.to_string exn);
         Eio.Time.Mono.sleep clock 0.1);
      loop ()
    in
    loop ()
  in
  for _ = 1 to extra_accept_domains do
    Fiber.fork_daemon ~sw (fun () -> Eio.Domain_manager.run domain_mgr accept_loop)
  done;
  accept_loop ()
;;
