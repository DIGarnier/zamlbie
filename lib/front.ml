(** The domain that takes all connections. It answers HTTP requests, passes players on to
    the worker of their match, and runs the {!Scheduler}. It never runs a match itself, so
    neither can disturb the other. *)

open Eio.Std

open struct
  let max_body_size = 65536L

  (* For everything a request takes, from the connection to the end of the answer. *)
  let request_timeout = 30.

  exception Unresponsive

  type news =
    | Report of Worker.report @@ aliased
    | Exited of Scheduler.ending  (** The last one of a domain. *)

  type t =
    { sw : Switch.t;
      clock : Eio.Time.Mono.ty r;
      domain_mgr : Eio.Domain_manager.ty r;
      linger : float;
      mutable scheduler : Scheduler.t;
      orders : Worker.order Mailbox.t iarray;
      (* From all workers, with the number of the sender. *)
      news : (int * news) Mailbox.t
    }

  (* On its own domain, which shares nothing with the front but mailboxes. *)
  let start_worker { sw; clock; domain_mgr; linger; news; orders; _ } id =
    let orders = Iarray.get orders id in
    Fiber.fork_daemon ~sw (fun () ->
      let ending : Scheduler.ending =
        match
          Eio.Domain_manager.run domain_mgr (fun () ->
            let report report = Mailbox.send news (id, Report report) in
            Worker.run ~clock ~linger ~id ~orders ~report)
        with
        | () -> Finished
        | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
        | exception exn ->
          Log.crash "worker" exn;
          Crashed
      in
      Mailbox.send news (id, Exited ending);
      `Stop_daemon)
  ;;

  (* Never waits, so every decision is carried out before the next one is made. *)
  let ask t event =
    let #(answer, scheduler, actions) = Scheduler.handle t.scheduler event in
    t.scheduler <- scheduler;
    List.iter
      (function
        | Scheduler.Start id -> start_worker t id
        | Tell (id, control) -> Mailbox.send (Iarray.get t.orders id) (Control control)
        | Discard_orders id ->
          Mailbox.discard (Iarray.get t.orders id) ~f:(function
            | Control _ -> ()
            | Player { game = _; socket } -> Socket.close socket))
      actions;
    answer
  ;;

  let rec listen_to_workers t =
    (match Mailbox.receive t.news with
     | id, Report report -> ask t (Report (id, report))
     | id, Exited ending ->
       ask t (Exited (id, ending));
       (* The memory it leaves behind is for the others to free. That could take forever, as
          the front allocates very little, and nobody else may be there. *)
       Gc.major ());
    listen_to_workers t
  ;;

  (* Passes the whole body to [continue]. *)
  let read_body reqd ~length continue =
    let body = Httpun.Reqd.request_body reqd in
    let buffer = Buffer.create length in
    let rec read () =
      Httpun.Body.Reader.schedule_read
        body
        ~on_eof:(fun () ->
          (* If the client left before sending everything, httpun has already
             answered, and a second answer would leave the connection stuck. *)
          if Buffer.length buffer = length then continue (Buffer.contents buffer))
        ~on_read:(fun data ~off ~len ->
          Buffer.add_string buffer (Bigstringaf.substring data ~off ~len);
          read ())
    in
    read ()
  ;;

  let create_game t body =
    match Message.http_request_of_string body with
    | exception (Yojson.Json_error _ | Atdgen_runtime.Oj_run.Error _) ->
      Error (`Bad_request, "Malformed request")
    | `GetLobbies -> Error (`Bad_request, "Invalid request type for /create_game")
    | `CreateGame config ->
      (match Rules.validate config with
       | Error reason -> Error (`Bad_request, reason)
       (* It would be over as soon as it starts. *)
       | Ok _ when config.max_player_count < 2 ->
         Error (`Bad_request, "it takes at least 2 players to play online")
       | Ok rules ->
         (match ask t (Create_game rules) with
          | Null ->
            Log.error "too many games to create another one";
            Error (`Service_unavailable, "Too many games, try again later")
          | This game ->
            Log.info
              "game %d: created for %d players, %s, %d by %d on %d floor(s), %s, %d s"
              game
              config.max_player_count
              (match config.map with
               | `Rooms -> "rooms"
               | `Maze -> "maze"
               | `Cave -> "cave"
               | `Warehouse -> "warehouse"
               | `Open -> "open"
               | `Mixed -> "mixed")
              config.width
              config.height
              config.number_of_floor
              (match config.repair with
               | `Wires -> "wires"
               | `Breakers -> "breakers")
              config.time_limit;
            Ok game))
  ;;

  let handle_request t { Gluten.Reqd.reqd; upgrade = _ } =
    let request : Httpun.Request.t = Httpun.Reqd.request reqd in
    let refuse status reason = Http1.reply reqd status (`HttpError reason) in
    match (request.meth, request.target) with
    | `POST, "/create_game" ->
      (match Httpun.Request.body_length request with
       | `Fixed length when Int64.compare length max_body_size <= 0 ->
         read_body reqd ~length:(Int64.to_int length) (fun body ->
           match create_game t body with
           | Error (status, reason) -> refuse status reason
           | Ok game -> Http1.reply reqd `OK (`GameCreated game))
       | `Fixed _ -> refuse `Payload_too_large "Request too large"
       | `Chunked | `Error _ -> refuse `Length_required "Content-Length is required")
    (* HEAD is how most uptime checkers ask. *)
    | (`GET | `HEAD), "/lobbies" -> Http1.reply reqd `OK (`Lobbies (ask t List_lobbies))
    (* Well-formed ones don't come here. *)
    | `GET, target when String.starts_with ~prefix:"/join/" target ->
      refuse `Bad_request "Invalid game id"
    | (`GET | `HEAD), target ->
      (match List.assoc_opt target Web_files.files with
       | Some { content; is_compressed } ->
         let content_type =
           match Filename.extension target with
           | ".png" -> "image/png"
           | ".webp" -> "image/webp"
           | ".js" -> "text/javascript; charset=utf-8"
           | ".json" -> "application/manifest+json"
           | _ -> "text/html; charset=utf-8"
         in
         Http1.reply_file reqd ~content_type ~is_compressed content
       | None -> refuse `Not_found "Not found")
    | _ -> refuse `Not_found "Not found"
  ;;

  (* The first line of what the client sent, without taking it: whoever serves the
     connection will read it again. [None] if it is longer than any request to join, or
     not complete after a few seconds. *)
  let peek_first_line ~clock socket =
    let buffer = Bytes.create 64 in
    let rec peek fd ~wait =
      Eio_unix.await_readable fd;
      let length = Unix.recv fd buffer 0 (Bytes.length buffer) [ MSG_PEEK ] in
      match Bytes.index_opt (Bytes.sub buffer 0 length) '\r' with
      | Some length -> Some (Bytes.sub_string buffer 0 length)
      | None when length = 0 || length = Bytes.length buffer || wait > 1. -> None
      | None ->
        (* It comes in pieces. There is no way to wait for just the next one, nor to see
           that the client has left. *)
        Eio.Time.Mono.sleep clock wait;
        peek fd ~wait:(2. *. wait)
    in
    Eio_unix.Fd.use_exn "peek" (Eio_unix.Net.fd socket) (peek ~wait:0.005)
  ;;

  let game_to_join line =
    match String.split_on_char ' ' line with
    | [ "GET"; target; _version ] ->
      (match String.split_on_char '/' target with
       | [ ""; "join"; game ] -> int_of_string_opt game
       | _ -> None)
    | _ -> None
  ;;

  let handle_connection t socket =
    Eio.Net.setsockopt socket Eio.Net.Sockopt.TCP_NODELAY true;
    let serve request_handler =
      Switch.run (fun sw -> Http1.serve ~sw ~request_handler socket)
    in
    let refuse status reason =
      serve (fun { Gluten.Reqd.reqd; upgrade = _ } ->
        Http1.reply reqd status (`HttpError reason))
    in
    match Option.bind (peek_first_line ~clock:t.clock socket) game_to_join with
    | None -> serve (handle_request t)
    | Some game ->
      (* Updates that can't leave at once must not pile up in the system's buffer, where it
         is too late to skip them. *)
      Eio.Net.setsockopt socket Eio.Net.Sockopt.SO_SNDBUF 16384;
      (match ask t (Join game) with
       | Ok worker ->
         Mailbox.send
           (Iarray.get t.orders worker)
           (Player { game; socket = Socket.detach socket })
       | Error refusal ->
         let status, reason =
           match refusal with
           | No_such_game -> (`Not_found, "Game not found!")
           | Already_started -> (`Conflict, "Game already started!")
         in
         Log.info "game %d: turned someone away: %s" game reason;
         refuse status reason)
  ;;
end

(** Takes the connections that come to [listening_socket], forever. *)
let run
      ?(linger = 10.)
      ~sw
      ~clock
      ~domain_mgr
      ~workers
      ~enough
      ~max_games
      listening_socket
  =
  let t =
    { sw;
      clock :> Eio.Time.Mono.ty r;
      domain_mgr :> Eio.Domain_manager.ty r;
      linger;
      scheduler = Scheduler.create ~workers ~enough ~max_games;
      orders = Iarray.init workers (fun _ -> Mailbox.create ());
      news = Mailbox.create ()
    }
  in
  Fiber.fork_daemon ~sw (fun () -> listen_to_workers t);
  let rec accept () =
    (try
       Eio.Net.accept_fork
         listening_socket
         ~sw
         ~on_error:(Log.crash "connection")
         (fun socket _client_addr ->
           Fiber.first
             (fun () -> handle_connection t socket)
             (fun () ->
               Eio.Time.Mono.sleep clock request_timeout;
               raise Unresponsive))
     with
     | (Eio.Io _ | Unix.Unix_error _) as exn ->
       (* Such as running out of file descriptors: wait for some to be freed. *)
       Log.error "cannot accept connections: %s" (Printexc.to_string exn);
       Eio.Time.Mono.sleep clock 0.1);
    accept ()
  in
  accept ()
;;
