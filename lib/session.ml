(** The connection of a player to a match, from the websocket handshake to the end. The
    front has read the request without taking it, and knows it is to join this match. *)

open Eio.Std

(** A client that was too slow, or vanished. *)
exception Unresponsive

open struct
  (* Why a player no longer plays. *)
  type ending =
    | Sent_away  (* The match is over, or goes on without them. *)
    | Quit
    | Closed

  let sha1 s = Digestif.SHA1.(digest_string s |> to_raw_string)

  (* Player commands are tiny. *)
  let max_message_size = 4096

  (* A client this slow to send the rest of the request, take a message, or close, is
     given up on. *)
  let handshake_timeout = 10.
  let stall_timeout = 30.
  let close_timeout = 5.

  (* Shows the match to the player and passes their commands on, until the match
     ends for them, they leave, or their connection closes. *)
  let play ~clock ~wsd ~frames ~fd game_match seat =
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
      if is_stuck || not (Ws.Frames.check_alive frames wsd) then raise Unresponsive;
      watch_for_stall in_flight
    in
    let rec show_screens () =
      match Match.Seat.next_screen seat with
      | Waiting waiting ->
        send (Waiting waiting);
        show_screens ()
      | View view ->
        send (Update view);
        show_screens ()
      | Game_over standing ->
        send (Game_over standing);
        show_screens ()
      | Aborted -> Sent_away
    in
    let has_complained = ref false in
    let rec handle_commands () =
      match Ws.Frames.next frames with
      | Closed -> Closed
      | Message text ->
        (match Protocol.decode_command text with
         | Some (Move move) ->
           Match.Seat.move seat move;
           handle_commands ()
         | Some Act ->
           Match.Seat.act seat;
           handle_commands ()
         | Some (Panel panel) ->
           Match.Seat.put seat panel;
           handle_commands ()
         | Some Ready ->
           Match.get_ready game_match seat;
           handle_commands ()
         | Some Quit -> Quit
         | None ->
           (* Once, as there could be any number of them. *)
           if not !has_complained
           then
             Match.log
               game_match
               "ignoring malformed messages of player %d"
               (Match.Seat.id seat);
           has_complained := true;
           handle_commands ())
    in
    let send_events () =
      send (Joined (Match.Seat.id seat));
      Match.Seat.set_send_now seat (fun builder ->
        let #(off, len) = Protocol.encode_update_in_place builder in
        Ws.Frames.send_now fd wsd (View.Builder.bytes builder) ~off ~len);
      show_screens ()
    in
    let left why = Match.log game_match "player %d left: %s" (Match.Seat.id seat) why in
    match Fiber.any [ send_events; handle_commands; (fun () -> watch_for_stall None) ] with
    | Sent_away -> left "the match is over for them"
    | Quit -> left "they quit"
    | Closed -> left "their connection was closed"
    | exception exn ->
      left
        (match exn with
         | Unresponsive -> "they no longer answered"
         (* It is what this fiber depends on. *)
         | Eio.Cancel.Cancelled _ -> "their connection was lost"
         | _ -> "an error");
      raise exn
  ;;

  let websocket_session ~clock ~wsd ~frames ~fd game_match =
    let result =
      match game_match with
      | None -> Error Match.Finished
      | Some game_match -> Match.with_seat game_match (play ~clock ~wsd ~frames ~fd game_match)
    in
    (match result with
     | Ok () -> ()
     | Error refusal ->
       let reason = Match.refusal_to_string refusal in
       Option.iter (fun t -> Match.log t "turned someone away: %s" reason) game_match;
       Ws.Frames.send wsd (Protocol.encode (Rejected reason)));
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
    raise Unresponsive
  ;;

  let request_handler ~conn_sw ~clock ~upgraded ~fd game_match { Gluten.Reqd.reqd; upgrade } =
    let upgrade_handler () =
      Promise.resolve upgraded ();
      let frames = Ws.Frames.create ~max_message_size in
      let ws_connection =
        Httpun_ws.Server_connection.create_websocket (fun wsd ->
          (* A daemon of the connection's switch, so that the session, and with it
             the player's seat, can't outlive the connection however it ends. *)
          Fiber.fork_daemon ~sw:conn_sw (fun () ->
            (* The socket stays open for as long as we hold its descriptor. *)
            Eio_unix.Fd.use_exn "session" fd (fun fd ->
              websocket_session ~clock ~wsd ~frames ~fd game_match));
          Ws.Frames.handlers frames wsd)
      in
      upgrade (Gluten.make (module Httpun_ws.Server_connection) ws_connection)
    in
    match Httpun_ws.Handshake.respond_with_upgrade ~sha1 reqd upgrade_handler with
    | Ok () -> ()
    | Error error -> Http1.reply reqd `Bad_request (`HttpError error)
  ;;
end

(** Serves the player until the connection ends. [None] is a match that is over. *)
let run ~clock game_match socket =
  Switch.run (fun conn_sw ->
    let is_upgraded, upgraded = Promise.create () in
    Fiber.fork_daemon ~sw:conn_sw (fun () ->
      Fiber.first
        (fun () -> Promise.await is_upgraded)
        (fun () ->
          Eio.Time.Mono.sleep clock handshake_timeout;
          raise Unresponsive);
      `Stop_daemon);
    Http1.serve
      ~sw:conn_sw
      ~request_handler:(request_handler
           ~conn_sw
           ~clock
           ~upgraded
           ~fd:(Eio_unix.Net.fd socket)
           game_match)
      socket)
;;
