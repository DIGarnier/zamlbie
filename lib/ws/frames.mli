(** Turns httpun-ws's frame callbacks into a stream of whole messages. Used by
    both ends of a connection.

    Each direction of a websocket is in one of three states:

    {v
      Between_messages --(first fragment)--> In_message --(last)--> Between_messages
      any state --(close frame, or the peer breaking the protocol)--> Closed
    v}

    [Closed] is final. A connection can also die without any frame telling so;
    whoever runs the connection calls {!close} once it is over. *)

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

(** Sends a text message; does nothing if the connection is closing. *)
val send : Httpun_ws.Wsd.t -> string -> unit

(** Waits until everything sent so far was handed to the operating system, or
    the connection is closing. *)
val flush : Httpun_ws.Wsd.t -> unit

(** Starts closing the connection. Does nothing if it is already closing. *)
val send_close :
  ?code:Httpun_ws.Websocket.Close_code.standard -> Httpun_ws.Wsd.t -> unit
