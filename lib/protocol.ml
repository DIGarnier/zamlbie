(** The websocket protocol, typed by the phase a connection is in.

    A client is first {!joining}, and is {!playing} once the server has said
    [Joined]. The phase decides which events can be sent or received, so that
    joining twice or an update before joining can't be written on the server, and
    can't get past {!decode} on the client.

    Every message is a byte telling what it is, followed by its content. *)

(** Changes when a client and a server of before and after can't play together. So must the
    one in servers.json, which tells old clients. *)
let version = 3

type joining = private Joining_phase
type playing = private Playing_phase

type _ phase =
  | Joining : joining phase
  | Playing : playing phase

type _ event =
  | Joined : int -> joining event
  | Rejected : string -> joining event
  | Update : View.t -> playing event
  | Game_over : Game.result -> playing event

open struct
  (* What became of the player, then how many escaped, were infected and were left behind,
     as 16 bits each. *)
  let string_of_result ({ fate; escaped; infected; left_behind } : Game.result) =
    let result = Bytes.create 7 in
    Bytes.set
      result
      0
      (match fate with
       | Escaped -> 'E'
       | Infected -> 'I'
       | Left_behind -> 'L'
       | First_zombie -> 'Z');
    List.iteri
      (fun i count -> Bytes.set_uint16_be result (1 + (2 * i)) count)
      [ escaped; infected; left_behind ];
    Bytes.to_string result
  ;;

  let result_of_string s : Game.result option =
    let result fate : Game.result option =
      let count i = String.get_uint16_be s (1 + (2 * i)) in
      Some { fate; escaped = count 0; infected = count 1; left_behind = count 2 }
    in
    match if String.length s = 7 then s.[0] else ' ' with
    | 'E' -> result Escaped
    | 'I' -> result Infected
    | 'L' -> result Left_behind
    | 'Z' -> result First_zombie
    | _ -> None
  ;;
end

let encode (type p) (event : p event) =
  match event with
  | Joined id -> Printf.sprintf "J%d" id
  | Rejected reason -> "R" ^ reason
  | Update view -> "U" ^ View.to_string view
  | Game_over result -> "G" ^ string_of_result result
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
    (match result_of_string (content ()) with
     | Some result -> Ok (Game_over result)
     | None -> Error "malformed result")
  | Joining, _ -> Error "unexpected message while joining"
  | Playing, _ -> Error "unexpected message while playing"
;;

(** Commands are the same in every phase. *)
type command =
  | Move of Game.move
  | Quit

let encode_command = function
  | Move `Up -> "u"
  | Move `Down -> "d"
  | Move `Left -> "l"
  | Move `Right -> "r"
  | Quit -> "q"
;;

let decode_command = function
  | "u" -> Some (Move `Up)
  | "d" -> Some (Move `Down)
  | "l" -> Some (Move `Left)
  | "r" -> Some (Move `Right)
  | "q" -> Some Quit
  | _ -> None
;;
