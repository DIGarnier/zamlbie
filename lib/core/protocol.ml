(** The websocket protocol, typed by the phase a connection is in.

    A client is first {!joining}, and is {!playing} once the server has said
    [Joined]. The phase decides which events can be sent or received, so that
    joining twice or an update before joining can't be written on the server, and
    can't get past {!decode} on the client.

    Every message is a byte telling what it is, followed by its content. *)

(** Changes when a client and a server of before and after can't play together. So must the
    one in servers.json, which tells old clients. *)
let version = 4

type joining = private Joining_phase
type playing = private Playing_phase

type _ phase =
  | Joining : joining phase
  | Playing : playing phase

type _ event =
  | Joined : int -> joining event
  | Rejected : string -> joining event
  | Update : View.t -> playing event
  | Game_over : Standing.t -> playing event
  (** Sent again when the standing changes, until the next game or the end. *)

open struct
  (* What became of the player, whether they are ready, then all the numbers, as 16 bits
     each. *)
  let numbers = 10
  let no_time = 0xffff

  let string_of_standing (standing : Standing.t) =
    let { Standing.result; round; points; best; here; ready; is_ready; starts_in } =
      standing
    in
    let bytes = Bytes.create (2 + (2 * numbers)) in
    Bytes.set
      bytes
      0
      (match result.fate with
       | Escaped -> 'E'
       | Infected -> 'I'
       | Left_behind -> 'L'
       | First_zombie -> 'Z');
    Bytes.set bytes 1 (if is_ready then 'R' else '-');
    List.iteri
      (fun i number -> Bytes.set_uint16_be bytes (2 + (2 * i)) (Int.min number 0xffff))
      [ result.escaped;
        result.infected;
        result.left_behind;
        result.catches;
        round;
        points;
        best;
        here;
        ready;
        Option.value starts_in ~default:no_time
      ];
    Bytes.to_string bytes
  ;;

  let standing_of_string s : Standing.t option =
    let number i = String.get_uint16_be s (2 + (2 * i)) in
    let standing (fate : Game.fate) is_ready : Standing.t option =
      Some
        { result =
            { fate;
              escaped = number 0;
              infected = number 1;
              left_behind = number 2;
              catches = number 3
            };
          round = number 4;
          points = number 5;
          best = number 6;
          here = number 7;
          ready = number 8;
          is_ready;
          starts_in = (if number 9 = no_time then None else Some (number 9))
        }
    in
    let of_fate is_ready =
      match s.[0] with
      | 'E' -> standing Escaped is_ready
      | 'I' -> standing Infected is_ready
      | 'L' -> standing Left_behind is_ready
      | 'Z' -> standing First_zombie is_ready
      | _ -> None
    in
    match if String.length s = 2 + (2 * numbers) then s.[1] else ' ' with
    | 'R' -> of_fate true
    | '-' -> of_fate false
    | _ -> None
  ;;
end

let encode (type p) (event : p event) =
  match event with
  | Joined id -> Printf.sprintf "J%d" id
  | Rejected reason -> "R" ^ reason
  | Update view -> "U" ^ View.to_string view
  | Game_over standing -> "G" ^ string_of_standing standing
;;

(** Makes an [Update] of the view that was just built, in place. Returns where in the bytes
    of the builder it starts, and its length. *)
let[@zero_alloc] encode_update_in_place builder =
  let off = View.Builder.headroom - 1 in
  Bytes.set (View.Builder.bytes builder) off 'U';
  #(off, View.Builder.length builder + 1)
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
  | Act  (** Flips a breaker, or makes a shelf fall. Zombies lunge. *)
  | Panel of Panel.t  (** How all of the panel in front of them is now. *)
  | Play_again
  | Quit

let encode_command = function
  | Move `Up -> "u"
  | Move `Down -> "d"
  | Move `Left -> "l"
  | Move `Right -> "r"
  | Act -> "b"
  | Panel panel -> "w" ^ string_of_int (Panel.to_int panel)
  | Play_again -> "p"
  | Quit -> "q"
;;

let decode_command = function
  | "u" -> Some (Move `Up)
  | "d" -> Some (Move `Down)
  | "l" -> Some (Move `Left)
  | "r" -> Some (Move `Right)
  | "b" -> Some Act
  | "p" -> Some Play_again
  | "q" -> Some Quit
  | command when String.starts_with ~prefix:"w" command ->
    let number = String.sub command 1 (String.length command - 1) in
    (match Option.bind (int_of_string_opt number) Panel.of_int with
     (* [int_of_string] also takes the likes of "0x10" and "1_0". *)
     | Some panel when number = string_of_int (Panel.to_int panel) -> Some (Panel panel)
     | Some _ | None -> None)
  | _ -> None
;;
