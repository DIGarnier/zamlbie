(** A panel of nine wires to turn, for the current to go from the left to the right, both in
    the middle. A wire is straight or bent, and turns by a quarter at a time. *)

let size = 3
let tiles = size * size

include (struct
  (* Two bits for how much each tile is turned, then one for each that is bent. A straight one
     goes from left to right before it is turned, and a bent one from the top to the right. *)
  type t = int
  type turns = int

  let bits_of_turns = 2 * tiles
  let count = 1 lsl (bits_of_turns + tiles)
  let[@inline] to_int t = t
  let of_int i = if i >= 0 && i < count then Some i else None
  let is_bent t i = (t lsr (bits_of_turns + i)) land 1 = 1
  let quarters t i = (t lsr (2 * i)) land 3

  let turn t i =
    let all = 3 lsl (2 * i) in
    t land lnot all lor (((quarters t i + 1) land 3) lsl (2 * i))
  ;;

  let turns t = t land ((1 lsl bits_of_turns) - 1)
  let with_turns t turns = (t lsr bits_of_turns) lsl bits_of_turns lor turns
  let is_same_panel a b = a lsr bits_of_turns = b lsr bits_of_turns

  (* Three times six bits, as characters that are easy to send. *)
  let first = Char.code '0'

  let string_of_turns turns =
    String.init 3 (fun i -> Char.chr (first + ((turns lsr (6 * i)) land 63)))
  ;;

  let turns_of_string s =
    let part i = Char.code s.[i] - first in
    let is_valid i = part i >= 0 && part i < 64 in
    if String.length s = 3 && is_valid 0 && is_valid 1 && is_valid 2
    then Some (part 0 lor (part 1 lsl 6) lor (part 2 lsl 12))
    else None
  ;;

  (* Directions are 0 for up, 1 for right, 2 for down and 3 for left. *)
  let opposite direction = (direction + 2) land 3

  let ends t i =
    let turned = quarters t i in
    if is_bent t i then (turned, (turned + 1) land 3) else ((turned + 1) land 3, (turned + 3) land 3)
  ;;

  let next i direction =
    let x = i mod size
    and y = i / size in
    match direction with
    | 0 when y > 0 -> Some (i - size)
    | 1 when x < size - 1 -> Some (i + 1)
    | 2 when y < size - 1 -> Some (i + size)
    | 3 when x > 0 -> Some (i - 1)
    | _ -> None
  ;;

  let first_tile = size * (size / 2)
  let last_tile = first_tile + size - 1

  (* A wire has only two ends, so the current goes one way and never comes back. *)
  let follow t =
    let rec go i ~from reached =
      let a, b = ends t i in
      if a <> from && b <> from
      then (reached, false)
      else (
        let reached = i :: reached
        and direction = if a = from then b else a in
        match next i direction with
        | Some i -> go i ~from:(opposite direction) reached
        | None -> (reached, i = last_tile && direction = 1))
    in
    go first_tile ~from:3 []
  ;;

  let live t = fst (follow t)
  let is_solved t = snd (follow t)

  (* All the ways from the first tile to the last one, as the directions to take. *)
  let ways =
    let rec from i seen =
      if i = last_tile
      then [ [ 1 ] ]
      else
        List.concat_map
          (fun direction ->
            match next i direction with
            | Some next when not (List.mem next seen) ->
              List.map (List.cons direction) (from next (next :: seen))
            | Some _ | None -> [])
          [ 0; 1; 2; 3 ]
    in
    (* Neither straight ahead, nor through all of them. *)
    List.filter
      (fun way -> List.length way = 5 || List.length way = 7)
      (from first_tile [ first_tile ])
  ;;

  (* How many turns it takes for a wire to have these ends. *)
  let turns_to t i ~from ~into =
    let rec go t n =
      let a, b = ends t i in
      if (a = from && b = into) || (a = into && b = from) then n else go (turn t i) (n + 1)
    in
    go t 0
  ;;

  let follow_way way ~f init =
    let rec go i ~from acc = function
      | [] -> acc
      | into :: way ->
        let acc = f acc i ~from ~into in
        (match next i into with
         | Some i -> go i ~from:(opposite into) acc way
         | None -> acc)
    in
    go first_tile ~from:3 init way
  ;;

  let turns_along way t =
    follow_way way 0 ~f:(fun n i ~from ~into ->
      if is_bent t i = (from <> opposite into) then n + turns_to t i ~from ~into else max_int / 100)
  ;;

  let make rng =
    let way = List.nth ways (Random.State.int rng (List.length ways)) in
    let bent = Random.State.bits rng land ((1 lsl tiles) - 1) in
    let bent =
      follow_way way bent ~f:(fun bent i ~from ~into ->
        let bit = 1 lsl i in
        if from = opposite into then bent land lnot bit else bent lor bit)
    in
    let rec turned () =
      let t = (bent lsl bits_of_turns) lor (Random.State.bits rng land ((1 lsl bits_of_turns) - 1)) in
      let least = List.fold_left (fun least way -> Int.min least (turns_along way t)) max_int ways in
      if least >= 4 && not (is_solved t) then t else turned ()
    in
    turned ()
  ;;

  let solution t =
    let _, way =
      List.fold_left
        (fun ((least, _) as best) way ->
          let turns = turns_along way t in
          if turns < least then (turns, way) else best)
        (max_int, [])
        ways
    in
    follow_way way [] ~f:(fun all i ~from ~into ->
      List.init (turns_to t i ~from ~into) (fun _ -> i) @ all)
  ;;
end :
sig
  type t : immediate

  (** How much each tile is turned, without what is on them. *)
  type turns : immediate

  (** It takes at least four turns. *)
  val make : Random.State.t -> t

  (** Tiles go from 0 to 8, row by row. *)
  val turn : t -> int -> t

  val is_bent : t -> int -> bool

  (** How many quarters it is turned by. *)
  val quarters : t -> int -> int

  (** The tiles that the current goes through, from the left. *)
  val live : t -> int list

  val is_solved : t -> bool

  (** The shortest one, as the tiles to turn. *)
  val solution : t -> int list

  val turns : t -> turns
  val with_turns : t -> turns -> t

  (** Whether there is the same on their tiles. *)
  val is_same_panel : t -> t -> bool

  val string_of_turns : turns -> string
  val turns_of_string : string -> turns option

  (** In 27 bits. *)
  val to_int : t -> int
  [@@zero_alloc]

  val of_int : int -> t option
end)

(** The panel that a client shows. Tiles turn at once there, and the server is told how they
    all are each time: it doesn't matter if it misses one. *)
module Board : sig
  type wiring := t
  type t

  (** Nothing to show. *)
  val none : t

  (** When a view comes, with the panel in it. *)
  val next : t -> wiring option -> now:float -> t

  (** The player turns a tile. There is nothing to tell if it doesn't. *)
  val turn : t -> int -> now:float -> (t * turns) option

  (** What the player should see. It stays for a moment once it is solved. *)
  val look : t -> now:float -> wiring option
end = struct
  type board =
    { wiring : t;
      touched : float
    }

  type nonrec t = board option

  let none = None

  (* By then, the server has heard of all that was done here. *)
  let patience = 1.5

  (* How long it stays when it is solved. *)
  let lasts = 0.9

  let next t wiring ~now =
    match (t, wiring) with
    | Some board, Some wiring
      when is_same_panel board.wiring wiring && now < board.touched +. patience -> t
    | _, Some wiring -> Some { wiring; touched = neg_infinity }
    | Some board, None when is_solved board.wiring && now < board.touched +. lasts -> t
    | _, None -> None
  ;;

  let turn t i ~now =
    match t with
    | Some { wiring; _ } when i >= 0 && i < tiles && not (is_solved wiring) ->
      let wiring = turn wiring i in
      Some (Some { wiring; touched = now }, turns wiring)
    | Some _ | None -> None
  ;;

  let look t ~now =
    match t with
    | Some { wiring; touched } when (not (is_solved wiring)) || now < touched +. lasts ->
      Some wiring
    | Some _ | None -> None
  ;;
end
