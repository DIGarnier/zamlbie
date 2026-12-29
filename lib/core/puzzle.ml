(** What the puzzle of a panel has to be: nine cells to press, until it is solved.

    To add one, write it in its own file, then add it to [repair] in game.atd, and to the lists
    of {!Panel} and {!Repair}. How it is opened, sent, shown and heard is the same for all. *)

let size = 3
let cells = size * size

(** States are numbers below this. *)
let count = 1 lsl 27

(** What is on a cell. *)
type face =
  | End
  | Straight
  | Bent
  | Tee

(** Where the wire of a cell goes, a bit for each direction: up, right, down, then left. *)
let ends_of face ~quarters =
  let ends =
    match face with
    | End -> 0b0001
    | Straight -> 0b1010
    | Bent -> 0b0011
    | Tee -> 0b0111
  in
  ((ends lsl quarters) lor (ends lsr (4 - quarters))) land 0b1111
;;

type cell =
  { face : face;
    quarters : int;  (** How much it is turned. *)
    is_lit : bool
  }

module type S = sig
  type t : immediate

  (** What to do, in at most 20 letters. *)
  val title : string

  (** The same for those who have never seen it, in a sentence or two. *)
  val how : string

  (** Whether something comes in on the left, in the middle. *)
  val has_source : bool

  (** Not solved yet, but it can be. *)
  val make : Random.State.t -> t

  (** Cells go from 0 to 8, row by row. *)
  val press : t -> int -> t

  val is_solved : t -> bool

  (** The fewest cells to press, in any order. *)
  val solution : t -> int list

  val cell : t -> int -> cell

  (** Whether presses can lead from one to the other. *)
  val is_same : t -> t -> bool

  val to_int : t -> int
  val of_int : int -> t option
end
