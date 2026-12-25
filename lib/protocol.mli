(** The websocket protocol, typed by the phase a connection is in.

    A client is first {!joining}, and is {!playing} once the server has said
    [Joined]. The phase decides which events can be sent or received, so that
    joining twice or an update before joining can't be written on the server,
    and can't get past {!decode} on the client. *)

type joining = private Joining_phase
type playing = private Playing_phase

type _ phase =
  | Joining : joining phase
  | Playing : playing phase

type _ event =
  | Joined : int -> joining event
  | Rejected : string -> joining event
  | Update : Game_t.game -> playing event
  | Game_over : Game_t.character_type -> playing event

val encode : _ event -> string

type 'phase decoded =
  | Event of 'phase event
  | Ignored  (** Valid, but of no interest in any phase. *)
  | Invalid of string  (** Malformed, or not allowed in this phase. *)

val decode : 'phase phase -> string -> 'phase decoded

(** Commands are the same in every phase. *)
type command = Message_t.client_message

val encode_command : command -> string
val decode_command : string -> command option
