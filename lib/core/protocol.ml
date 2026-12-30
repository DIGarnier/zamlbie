(** The websocket protocol, typed by the phase a connection is in.

    A client is first {!joining}, and is {!playing} once the server has said
    [Joined]. The phase decides which events can be sent or received, so that
    joining twice or an update before joining can't be written on the server, and
    can't get past {!decode} on the client.

    Every message is a byte telling what it is, followed by its content. *)

(** Changes when a client and a server of before and after can't play together. So must the
    one in servers.json, which tells old clients. *)
let version = 8

type joining = private Joining_phase
type playing = private Playing_phase

type _ phase =
  | Joining : joining phase
  | Playing : playing phase

type _ event =
  | Joined : int -> joining event
  | Rejected : string -> joining event
  | Waiting : Waiting.t -> playing event
  (** Until the first game that they play. Sent again when it changes. *)
  | Update : View.t -> playing event
  | Game_over : Standing.t -> playing event
  (** Sent again when the standing changes, until the next game or the end. *)

open struct
  (* A letter, then numbers of 16 bits. *)
  let string_of_numbers letter numbers =
    let bytes = Bytes.make (1 + (2 * List.length numbers)) letter in
    List.iteri
      (fun i number -> Bytes.set_uint16_be bytes (1 + (2 * i)) (Int.min number 0xffff))
      numbers;
    Bytes.to_string bytes
  ;;

  let number s i = String.get_uint16_be s (1 + (2 * i))
  let no_time = 0xffff

  (* Whether the player is ready, and 4 numbers. *)
  let waiting_length = 9

  let string_of_waiting { Waiting.here; seats; ready; is_ready; starts_in } =
    string_of_numbers
      (if is_ready then 'R' else '-')
      [ here; seats; ready; Option.value starts_in ~default:no_time ]
  ;;

  let waiting_of_string s : Waiting.t option =
    let waiting is_ready : Waiting.t option =
      let starts_in = number s 3 in
      Some
        { here = number s 0;
          seats = number s 1;
          ready = number s 2;
          is_ready;
          starts_in = (if starts_in = no_time then None else Some starts_in)
        }
    in
    match if String.length s = waiting_length then s.[0] else ' ' with
    | 'R' -> waiting true
    | '-' -> waiting false
    | _ -> None
  ;;

  (* What became of the player and 8 numbers, then what the next game waits for. *)
  let result_length = 17

  let string_of_standing { Standing.result; round; points; best; next } =
    let fate =
      match result.fate with
      | Escaped -> 'E'
      | Infected -> 'I'
      | Left_behind -> 'L'
      | First_zombie -> 'Z'
    in
    string_of_numbers
      fate
      [ result.escaped;
        result.infected;
        result.left_behind;
        result.first_zombies;
        result.catches;
        round;
        points;
        best
      ]
    ^ string_of_waiting next
  ;;

  let standing_of_string s : Standing.t option =
    let standing (fate : Game.fate) next : Standing.t =
      { result =
          { fate;
            escaped = number s 0;
            infected = number s 1;
            left_behind = number s 2;
            first_zombies = number s 3;
            catches = number s 4
          };
        round = number s 5;
        points = number s 6;
        best = number s 7;
        next
      }
    in
    if String.length s <> result_length + waiting_length
    then None
    else (
      let next = waiting_of_string (String.sub s result_length waiting_length) in
      match s.[0] with
      | 'E' -> Option.map (standing Escaped) next
      | 'I' -> Option.map (standing Infected) next
      | 'L' -> Option.map (standing Left_behind) next
      | 'Z' -> Option.map (standing First_zombie) next
      | _ -> None)
  ;;
end

let encode (type p) (event : p event) =
  match event with
  | Joined id -> Printf.sprintf "J%d" id
  | Rejected reason -> "R" ^ reason
  | Waiting waiting -> "W" ^ string_of_waiting waiting
  | Update view -> "U" ^ View.to_string view
  | Game_over standing -> "G" ^ string_of_standing standing
;;

(** Makes an [Update] of the view that was just built, in place. Returns where in the bytes
    of the builder it starts, and its length. *)
let[@zero_alloc] encode_update_in_place builder =
  let off = View.Builder.headroom - 1 in
  Bytes.set (View.Builder.bytes builder) off 'U';
  #(off, View.Builder.pack builder + 1)
;;

(** An error is a message that is malformed, or not allowed in this phase. *)
let decode (type p) (phase : p phase) message : (p event, string) result =
  let content () = String.sub message 1 (String.length message - 1) in
  match (phase, if message = "" then ' ' else message.[0]) with
  | Joining, 'J' ->
    (match int_of_string_opt (content ()) with
     (* [int_of_string] also takes the likes of "0x10" and "1_0". *)
     | Some id when content () = string_of_int id -> Ok (Joined id)
     | _ -> Error "malformed player id")
  | Joining, 'R' -> Ok (Rejected (content ()))
  | Playing, 'W' ->
    (match waiting_of_string (content ()) with
     | Some waiting -> Ok (Waiting waiting)
     | None -> Error "malformed news of who is there")
  | Playing, 'U' ->
    (match View.of_string (content ()) with
     | Some view -> Ok (Update view)
     | None -> Error "malformed update")
  | Playing, 'G' ->
    (match standing_of_string (content ()) with
     | Some standing -> Ok (Game_over standing)
     | None -> Error "malformed result")
  | Joining, _ -> Error "unexpected message while joining"
  | Playing, _ -> Error "unexpected message while playing"
;;

(** Commands are the same in every phase. *)
type command =
  | Move of Game.move
  | Act  (** Pulls a breaker, or makes a shelf fall. Zombies lunge. *)
  | Panel of Panel.t  (** How all of the panel in front of them is now. *)
  | Ready  (** For the next game, which doesn't have to wait for more players. *)
  | Quit

let encode_command = function
  | Move `Up -> "u"
  | Move `Down -> "d"
  | Move `Left -> "l"
  | Move `Right -> "r"
  | Act -> "b"
  | Panel panel -> "w" ^ string_of_int (Panel.to_int panel)
  | Ready -> "p"
  | Quit -> "q"
;;

let decode_command = function
  | "u" -> Some (Move `Up)
  | "d" -> Some (Move `Down)
  | "l" -> Some (Move `Left)
  | "r" -> Some (Move `Right)
  | "b" -> Some Act
  | "p" -> Some Ready
  | "q" -> Some Quit
  | command when String.starts_with ~prefix:"w" command ->
    let number = String.sub command 1 (String.length command - 1) in
    (match Option.bind (int_of_string_opt number) Panel.of_int with
     (* [int_of_string] also takes the likes of "0x10" and "1_0". *)
     | Some panel when number = string_of_int (Panel.to_int panel) -> Some (Panel panel)
     | Some _ | None -> None)
  | _ -> None
;;
