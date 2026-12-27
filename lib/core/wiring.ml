(** A panel of nine wires to turn, for the current to go from the left to the right, both in
    the middle. A wire is straight or bent, and turns by a quarter at a time. *)

open Puzzle

include (struct
  (* Two bits for how much each tile is turned, then one for each that is bent. A straight one
     goes from left to right before it is turned, and a bent one from the top to the right. *)
  type t = int

  let title = "Connect both sides"
  let how = "Turn the wires to bring the current from the left to the right."
  let has_ends = true

  let bits_of_turns = 2 * cells
  let to_int t = t
  let of_int i = if i >= 0 && i < count then Some i else None
  let is_bent t i = (t lsr (bits_of_turns + i)) land 1 = 1
  let quarters t i = (t lsr (2 * i)) land 3

  let press t i =
    let all = 3 lsl (2 * i) in
    t land lnot all lor (((quarters t i + 1) land 3) lsl (2 * i))
  ;;

  let is_same a b = a lsr bits_of_turns = b lsr bits_of_turns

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

  let is_solved t = snd (follow t)

  let cell t i =
    { face = (if is_bent t i then Bent else Straight);
      quarters = quarters t i;
      is_lit = List.mem i (fst (follow t))
    }
  ;;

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
      if (a = from && b = into) || (a = into && b = from) then n else go (press t i) (n + 1)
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
    let bent = Random.State.bits rng land ((1 lsl cells) - 1) in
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
  S)
