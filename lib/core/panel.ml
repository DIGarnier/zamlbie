(** A panel, whatever its puzzle is: a number, that says which one and how it is now. *)

type kind = [ `Wires ]

open struct
  let puzzles : (kind * (module Puzzle.S)) iarray =
    [: (`Wires, (module Wiring)) :]
  ;;
end

include (struct
  (* The place of the puzzle in the list, then its state. *)
  type t = int

  let count = Puzzle.count * Iarray.length puzzles
  let which t = t / Puzzle.count
  let puzzle t = snd (Iarray.get puzzles (which t))
  let pack which state = (which * Puzzle.count) + state
  let[@inline] to_int t = t

  let of_int i =
    if i < 0 || i >= count
    then None
    else (
      let (module P) = puzzle i in
      if Option.is_some (P.of_int (i mod Puzzle.count)) then Some i else None)
  ;;

  (* It was checked when it was made. *)
  let get (type a : immediate) (module P : Puzzle.S with type t = a) t : a =
    Option.get (P.of_int (t mod Puzzle.count))
  ;;

  let make rng (kind : kind) =
    let which = Option.get (Iarray.find_index (fun (other, _) -> other = kind) puzzles) in
    let (module P) = snd (Iarray.get puzzles which) in
    pack which (P.to_int (P.make rng))
  ;;

  let press t i =
    let (module P) = puzzle t in
    pack (which t) (P.to_int (P.press (get (module P) t) i))
  ;;

  let is_solved t =
    let (module P) = puzzle t in
    P.is_solved (get (module P) t)
  ;;

  let solution t =
    let (module P) = puzzle t in
    P.solution (get (module P) t)
  ;;

  let cell t i =
    let (module P) = puzzle t in
    P.cell (get (module P) t) i
  ;;

  let is_same a b =
    let (module P) = puzzle a in
    which a = which b && P.is_same (get (module P) a) (get (module P) b)
  ;;

  let rec another rng t =
    let (module P) = puzzle t in
    let other = pack (which t) (P.to_int (P.make rng)) in
    if is_same t other then another rng t else other
  ;;

  let title t =
    let (module P) = puzzle t in
    P.title
  ;;

  let has_source t =
    let (module P) = puzzle t in
    P.has_source
  ;;

  let how kind =
    let (module P) = Iarray.to_list puzzles |> List.assoc kind in
    P.how
  ;;
end :
sig
  type t : immediate

  val make : Random.State.t -> kind -> t

  (** Of the same kind, but not {!is_same}. *)
  val another : Random.State.t -> t -> t

  (** These are as in {!Puzzle.S}. *)
  val press : t -> int -> t

  val is_solved : t -> bool
  val solution : t -> int list
  val cell : t -> int -> Puzzle.cell

  (** With the same puzzle too. *)
  val is_same : t -> t -> bool

  val title : t -> string
  val has_source : t -> bool
  val how : kind -> string

  (** Below [count], which is less than 2{^30}. *)
  val to_int : t -> int
  [@@zero_alloc]

  val count : int
  val of_int : int -> t option
end)
