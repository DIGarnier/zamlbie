(** What the puzzle of a panel has to be: nine cells to press, until it is solved.

    To add one, write it in its own file, then add it to [repair] in game.atd, and to the lists
    of {!Panel} and {!Repair}. How it is opened, sent, shown and heard is the same for all. *)

let size = 3
let cells = size * size

(** States are numbers below this. *)
let count = 1 lsl 27

(** What is on a cell. *)
type face =
  | Straight  (** A wire from left to right, before it is turned. *)
  | Bent  (** A wire from the top to the right, before it is turned. *)
  | Bulb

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

  (** Whether something comes in on the left, and must go out on the right. *)
  val has_ends : bool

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
