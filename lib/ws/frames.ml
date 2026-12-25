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

  type t =
    { max_message_size : int;
      incoming : incoming Eio.Stream.t;
      mutable state : state
    }

  let create ~max_message_size =
    { max_message_size; incoming = Eio.Stream.create 64; state = Between_messages }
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

  let handlers t wsd =
    let frame ~(opcode : Httpun_ws.Websocket.Opcode.t) ~is_fin ~len payload =
      let ignore_payload () = read_payload payload ~on_data:ignore ~on_end:ignore in
      match (opcode, t.state) with
      | `Connection_close, _ ->
        ignore_payload ();
        send_close wsd;
        close t
      | `Ping, _ ->
        let buffer = Buffer.create 125 in
        read_payload payload ~on_data:(fun data -> Buffer.add_string buffer data) ~on_end:(fun () ->
          if not (Wsd.is_closed wsd)
          then (
            let len = Buffer.length buffer in
            let buffer = Bigstringaf.of_string ~off:0 ~len (Buffer.contents buffer) in
            Wsd.send_pong ~application_data:{ Httpun.IOVec.buffer; off = 0; len } wsd))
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

  val handlers : t -> Httpun_ws.Wsd.t -> Httpun_ws.Websocket_connection.input_handlers

  (** Sends a binary message; does nothing if the connection is closing. *)
  val send : Httpun_ws.Wsd.t -> string -> unit

  (** Waits until everything sent so far was handed to the operating system, or
      the connection is closing. *)
  val flush : Httpun_ws.Wsd.t -> unit

  (** Starts closing the connection. Does nothing if it is already closing. *)
  val send_close :
    ?code:Httpun_ws.Websocket.Close_code.standard -> Httpun_ws.Wsd.t -> unit
end)
