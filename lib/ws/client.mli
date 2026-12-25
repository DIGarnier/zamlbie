type t

(** Connect to a [ws://] or [wss://] (also accepts [http(s)://]) endpoint and
    perform the websocket handshake. The connection lives until [sw] is
    released. Raises [Failure] if the endpoint cannot be reached or rejects
    the handshake. *)
val connect : sw:Eio.Switch.t -> env:Eio_unix.Stdenv.base -> Uri.t -> t

(** Waits for the next complete message. Must not be called again after
    [Closed]. *)
val receive : t -> Frames.incoming

(** Does nothing if the connection is closing. *)
val send : t -> string -> unit

val close : t -> unit
