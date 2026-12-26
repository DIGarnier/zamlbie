(** Turns httpun-ws's frame callbacks into a stream of whole messages. Used by
    both ends of a connection.

    Each direction of a websocket is in one of three states:

    {v
      Between_messages --(first fragment)--> In_message --(last)--> Between_messages
      any state --(close frame, or the peer breaking the protocol)--> Closed
    v}

    [Closed] is final. A connection can also die without any frame telling so;
    whoever runs the connection calls {!close} once it is over. *)

open Eio.Std

include (struct
  module Wsd = Httpun_ws.Wsd

  type incoming =
    | Message of string
    | Closed

  type state =
    | Between_messages
    | In_message of Buffer.t
    | Finished

  (* At most one pong waits to be written, and then the newest ping is answered: a
     peer that sends pings without reading the answers must not fill our memory. *)
  type pong =
    | Idle
    | Writing of { newest_ping : string option }

  type t =
    { max_message_size : int;
      incoming : incoming Eio.Stream.t;
      mutable state : state;
      mutable pong : pong;
      (* Whether anything has come from the peer since the last [check_alive]. *)
      mutable heard : bool
    }

  let create ~max_message_size =
    { max_message_size;
      incoming = Eio.Stream.create 64;
      state = Between_messages;
      pong = Idle;
      heard = true
    }
  ;;

  let next t = Eio.Stream.take t.incoming

  let close t =
    match t.state with
    | Finished -> ()
    | Between_messages | In_message _ ->
      t.state <- Finished;
      Eio.Stream.add t.incoming Closed
  ;;

  let send_close ?(code = `Normal_closure) wsd =
    if not (Wsd.is_closed wsd)
    then Wsd.close ~code:(code :> Httpun_ws.Websocket.Close_code.t) wsd
  ;;

  let send wsd message =
    if not (Wsd.is_closed wsd)
    then (
      (* A client masks the bytes in place, so they must be a copy. *)
      let payload = Bytes.of_string message in
      Wsd.send_bytes wsd ~kind:`Binary payload ~off:0 ~len:(Bytes.length payload))
  ;;

  external send_nowait
    :  Unix.file_descr
    -> Bytes.t
    -> int
    -> int
    -> int
    = "zamlbie_send_now"
  [@@noalloc]

  let header_size = 4

  let[@zero_alloc] send_now fd wsd bytes ~off ~len =
    if off < header_size || len > 0xffff then invalid_arg "Ws.Frames.send_now";
    Wsd.is_idle wsd
    && (
      (* A final, binary and unmasked frame. *)
      let start = if len < 126 then off - 2 else off - 4 in
      Bytes.set bytes start '\x82';
      if len < 126
      then Bytes.set bytes (start + 1) (Char.unsafe_chr len)
      else (
        Bytes.set bytes (start + 1) '\x7e';
        Bytes.set bytes (start + 2) (Char.unsafe_chr (len lsr 8));
        Bytes.set bytes (start + 3) (Char.unsafe_chr (len land 0xff)));
      let total = off + len - start in
      let sent = send_nowait fd bytes start total in
      if sent > 0 && sent < total
      then
        (Wsd.send_raw [@zero_alloc assume]) wsd bytes ~off:(start + sent) ~len:(total - sent);
      sent > 0)
  ;;

  let flush wsd =
    if not (Wsd.is_closed wsd)
    then (
      let flushed, resolve = Promise.create () in
      Wsd.flushed wsd (fun () -> Promise.resolve resolve ());
      Promise.await flushed)
  ;;

  (* Every payload must be read to its end, wanted or not: the frames after it are
     held back until then. *)
  let read_payload payload ~on_data ~on_end =
    let rec read () =
      Httpun_ws.Payload.schedule_read
        payload
        ~on_eof:on_end
        ~on_read:(fun data ~off ~len ->
          on_data (Bigstringaf.substring data ~off ~len);
          read ())
    in
    read ()
  ;;

  let fail t wsd code =
    send_close ~code wsd;
    close t
  ;;

  let handle_data_frame t wsd buffer ~is_fin ~len payload =
    if len < 0 || Buffer.length buffer + len > t.max_message_size
    then fail t wsd `Message_too_big;
    let still_open () =
      match t.state with
      | Between_messages | In_message _ -> true
      | Finished -> false
    in
    if still_open () then t.state <- In_message buffer;
    read_payload
      payload
      ~on_data:(fun data -> if still_open () then Buffer.add_string buffer data)
      ~on_end:(fun () ->
        if is_fin && still_open ()
        then (
          t.state <- Between_messages;
          Eio.Stream.add t.incoming (Message (Buffer.contents buffer))))
  ;;

  let rec answer_ping t wsd data =
    match t.pong with
    | Writing _ -> t.pong <- Writing { newest_ping = Some data }
    | Idle ->
      if not (Wsd.is_closed wsd)
      then (
        t.pong <- Writing { newest_ping = None };
        let len = String.length data in
        let buffer = Bigstringaf.of_string ~off:0 ~len data in
        Wsd.send_pong ~application_data:{ Httpun.IOVec.buffer; off = 0; len } wsd;
        Wsd.flushed wsd (fun () ->
          let newest_ping =
            match t.pong with
            | Writing { newest_ping } -> newest_ping
            | Idle -> None
          in
          t.pong <- Idle;
          Option.iter (answer_ping t wsd) newest_ping))
  ;;

  let check_alive t wsd =
    let heard = t.heard in
    t.heard <- false;
    if not (Wsd.is_closed wsd) then Wsd.send_ping wsd;
    heard
  ;;

  let handlers t wsd =
    let frame ~(opcode : Httpun_ws.Websocket.Opcode.t) ~is_fin ~len payload =
      t.heard <- true;
      let ignore_payload () = read_payload payload ~on_data:ignore ~on_end:ignore in
      match (opcode, t.state) with
      | `Connection_close, _ ->
        ignore_payload ();
        send_close wsd;
        close t
      (* The limits the protocol sets, without which a single ping could fill our
         memory. *)
      | (`Ping | `Pong), _ when len < 0 || len > 125 || not is_fin ->
        ignore_payload ();
        fail t wsd `Protocol_error
      | `Ping, _ ->
        let buffer = Buffer.create len in
        read_payload
          payload
          ~on_data:(fun data -> Buffer.add_string buffer data)
          ~on_end:(fun () -> answer_ping t wsd (Buffer.contents buffer))
      | (`Pong | `Other _), _ | _, Finished -> ignore_payload ()
      | (`Text | `Binary), Between_messages ->
        handle_data_frame t wsd (Buffer.create 256) ~is_fin ~len payload
      | `Continuation, In_message buffer ->
        handle_data_frame t wsd buffer ~is_fin ~len payload
      | `Continuation, Between_messages | (`Text | `Binary), In_message _ ->
        ignore_payload ();
        fail t wsd `Protocol_error
    in
    (* Messages received before a clean end of file may not have been handled yet,
       so only an error closes at once. *)
    let eof ?error () =
      match error with
      | Some (`Exn _) -> close t
      | None -> ()
    in
    { Httpun_ws.Websocket_connection.frame; eof }
  ;;
end :
sig
  type t

  type incoming =
    | Message of string
    | Closed  (** Always the last one, sent exactly once. *)

  (** Messages longer than [max_message_size] bytes close the connection. *)
  val create : max_message_size:int -> t

  (** Waits for the next message. Must not be called again after [Closed]. The peer
      is slowed down if messages are not taken fast enough. *)
  val next : t -> incoming

  (** To be called when nothing more can arrive. Does nothing if already closed. *)
  val close : t -> unit

  (** Pings the peer, and tells whether it has sent anything since the last call. *)
  val check_alive : t -> Httpun_ws.Wsd.t -> bool

  val handlers : t -> Httpun_ws.Wsd.t -> Httpun_ws.Websocket_connection.input_handlers

  (** Sends a binary message; does nothing if the connection is closing. *)
  val send : Httpun_ws.Wsd.t -> string -> unit

  (** The space {!send_now} needs in front of a message. *)
  val header_size : int

  (** Sends a binary message of a server straight to the socket, without waiting or waking
      anybody up. The bytes before [off] are overwritten with the header of the frame.
      Returns whether the message was sent. If not, because others are waiting to be sent
      or the system has no room, it must be sent with {!send}. *)
  val send_now
    :  Unix.file_descr
    -> Httpun_ws.Wsd.t
    -> Bytes.t
    -> off:int
    -> len:int
    -> bool
  [@@zero_alloc]

  (** Waits until everything sent so far was handed to the operating system, or
      the connection is closing. *)
  val flush : Httpun_ws.Wsd.t -> unit

  (** Starts closing the connection. Does nothing if it is already closing. *)
  val send_close :
    ?code:Httpun_ws.Websocket.Close_code.standard -> Httpun_ws.Wsd.t -> unit
end)
