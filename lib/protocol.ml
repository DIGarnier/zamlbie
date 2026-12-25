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

let encode (type phase) (event : phase event) =
  let message : Message_t.server_message =
    match event with
    | Joined id -> `Joined id
    | Rejected reason -> `Rejected reason
    | Update game -> `Update game
    | Game_over winner -> `GameOver winner
  in
  Message_j.string_of_server_message message
;;

type 'phase decoded =
  | Event of 'phase event
  | Ignored
  | Invalid of string

let decode (type p) (phase : p phase) text : p decoded =
  match (phase, Message_j.server_message_of_string text) with
  | exception (Yojson.Json_error _ | Atdgen_runtime.Oj_run.Error _) ->
    Invalid "malformed message from the server"
  | _, `Misc _ -> Ignored
  | Joining, `Joined id -> Event (Joined id)
  | Joining, `Rejected reason -> Event (Rejected reason)
  | Playing, `Update game -> Event (Update game)
  | Playing, `GameOver winner -> Event (Game_over winner)
  | Joining, (`Update _ | `GameOver _) -> Invalid "game message before joining"
  | Playing, `Joined _ -> Invalid "joined twice"
  | Playing, `Rejected reason -> Invalid ("rejected while playing: " ^ reason)
;;

type command = Message_t.client_message

let encode_command command = Message_j.string_of_client_message command

let decode_command text =
  match Message_j.client_message_of_string text with
  | command -> Some command
  | exception (Yojson.Json_error _ | Atdgen_runtime.Oj_run.Error _) -> None
;;
