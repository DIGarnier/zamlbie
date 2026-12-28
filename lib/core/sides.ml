(** The lamps on the sides of a generator, which works once they are all lit.

    They can come with breakers. The one of a side flips its lamp, and those of the sides next
    to it, around a corner. There is always a way to light all of them, and only one, whatever
    the order. *)

(** Where someone stands, for them to be next to the generator. *)
type side =
  | Up
  | Right
  | Down
  | Left

(** In the order they come around it. *)
let all = [ Up; Right; Down; Left ]

(** Where that is, from the generator. *)
let[@zero_alloc] dx = function
  | Up | Down -> 0
  | Right -> 1
  | Left -> -1
;;

let[@zero_alloc] dy = function
  | Left | Right -> 0
  | Up -> -1
  | Down -> 1
;;

(** As a number, from 0 to 3. *)
let[@zero_alloc] index = function
  | Up -> 0
  | Right -> 1
  | Down -> 2
  | Left -> 3
;;

type lamp =
  | No_lamp
  | Dark
  | Lit

include (struct
  (* A digit in base 3 for each side: 0 if there is no lamp, 1 if it is dark, 2 if it is lit. *)
  type t = int

  let count = 81
  let none = 0

  let[@zero_alloc] weight = function
    | Up -> 1
    | Right -> 3
    | Down -> 9
    | Left -> 27
  ;;

  let[@zero_alloc] get t side =
    match t / weight side mod 3 with
    | 0 -> No_lamp
    | 1 -> Dark
    | _ -> Lit
  ;;

  let set t side lamp =
    let digit =
      match lamp with
      | No_lamp -> 0
      | Dark -> 1
      | Lit -> 2
    in
    t + ((digit - (t / weight side mod 3)) * weight side)
  ;;

  let[@inline] to_int t = t
  let of_int i = if i >= 0 && i < count then Some i else None
  let with_lamps t = List.filter (fun side -> get t side <> No_lamp) all

  let[@zero_alloc] is_all_lit t =
    let[@inline] is_lit side =
      match get t side with
      | Dark -> false
      | No_lamp | Lit -> true
    in
    is_lit Up && is_lit Right && is_lit Down && is_lit Left
  ;;

  let[@zero_alloc] works t = t <> none && is_all_lit t

  let toggle t side =
    match get t side with
    | No_lamp -> t
    | Dark -> set t side Lit
    | Lit -> set t side Dark
  ;;

  let flipped_by t side =
    let next = function
      | Up -> Right
      | Right -> Down
      | Down -> Left
      | Left -> Up
    in
    match with_lamps t with
    | sides when not (List.mem side sides) -> []
    (* The same breakers for all would leave some without any way to light them. *)
    | [] | [ _ ] | [ _; _ ] -> [ side ]
    | sides -> List.filter (fun s -> s = side || next s = side || next side = s) sides
  ;;

  let flip t side = List.fold_left toggle t (flipped_by t side)

  let solution t =
    let rec try_all t chosen = function
      | [] -> if is_all_lit t then Some chosen else None
      | side :: sides ->
        (match try_all t chosen sides with
         | Some _ as found -> found
         | None -> try_all (flip t side) (side :: chosen) sides)
    in
    Option.value (try_all t [] (with_lamps t)) ~default:[]
  ;;

  let lit sides = List.fold_left (fun t side -> set t side Lit) none sides

  let scramble rng sides =
    let lit = lit sides in
    (* Or else one would only have to try each, and hardly walk around. *)
    let least =
      match List.length sides with
      | 4 -> 3
      | count -> Int.min 2 count
    in
    let rec go () =
      let chosen = List.filter (fun _ -> Random.State.bool rng) sides in
      if List.length chosen >= least then List.fold_left flip lit chosen else go ()
    in
    go ()
  ;;
end :
sig
  type t : immediate

  (** With no lamp at all. *)
  val none : t

  val get : t -> side -> lamp [@@zero_alloc]
  val set : t -> side -> lamp -> t

  (** There is at least one, and all are lit. *)
  val works : t -> bool [@@zero_alloc]

  (** The sides that have a lamp. *)
  val with_lamps : t -> side list

  (** The lamps that the breaker of a side changes, if there is one. *)
  val flipped_by : t -> side -> side list

  val flip : t -> side -> t

  (** The breakers to flip, once each, for all lamps to be lit. *)
  val solution : t -> side list

  (** Dark enough to need three breakers of four, or else two if there are as many. *)
  val scramble : Random.State.t -> side list -> t

  (** Below [count]. *)
  val to_int : t -> int
  [@@zero_alloc]

  val count : int
  val of_int : int -> t option
end)
