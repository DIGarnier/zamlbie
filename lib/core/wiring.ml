(** A panel of nine tiles to turn, until the current that comes in on the left lights them all.
    A tile has one to three ends, and turns by a quarter at a time. *)

open Puzzle

include (struct
  (* Two bits for how much each tile is turned, then which of the [shapes] they are. *)
  type t = int

  let title = "Light every tile"
  let how = "Turn the tiles until they all light up."
  let has_source = true
  let bits_of_turns = 2 * cells
  let first = size * (size / 2)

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

  (* The tiles that the current reaches, a bit for each. Both of two tiles need an end where
     they meet. *)
  let reached (ends : int -> int) =
    let has i direction = (ends i lsr direction) land 1 = 1 in
    let rec go lit i ~from =
      if (lit lsr i) land 1 = 1 || not (has i from)
      then lit
      else
        List.fold_left
          (fun lit direction ->
            match next i direction with
            | Some next when has i direction -> go lit next ~from:((direction + 2) land 3)
            | Some _ | None -> lit)
          (lit lor (1 lsl i))
          [ 0; 1; 2; 3 ]
    in
    go 0 first ~from:3
  ;;

  let all = (1 lsl cells) - 1

  (* All the ways to join the tiles without a loop, as the ends of each. A tile with four
     ends would have nothing to turn. *)
  let ways =
    let joints =
      List.concat_map
        (fun i -> List.filter_map (fun side -> Option.map (fun j -> (i, side, j)) (next i side)) [ 1; 2 ])
        (List.init cells Fun.id)
    in
    let rec choose n = function
      | _ when n = 0 -> [ [] ]
      | [] -> []
      | joint :: others -> List.map (List.cons joint) (choose (n - 1) others) @ choose n others
    in
    choose (cells - 1) joints
    |> List.map (fun chosen ->
      let ends = Array.make cells 0 in
      let add i direction = ends.(i) <- ends.(i) lor (1 lsl direction) in
      add first 3;
      List.iter
        (fun (i, side, j) ->
          add i side;
          add j ((side + 2) land 3))
        chosen;
      Iarray.of_array ends)
    |> List.filter (fun ends ->
      reached (Iarray.get ends) = all && not (Iarray.exists (( = ) 15) ends))
  ;;

  (* What the tiles can be, with all that solves them. *)
  let shapes =
    let face ends =
      List.find
        (fun face -> List.exists (fun quarters -> ends_of face ~quarters = ends) [ 0; 1; 2; 3 ])
        [ End; Straight; Bent; Tee ]
    in
    let with_faces = List.map (fun ways -> (Iarray.map face ways, ways)) ways in
    List.sort_uniq compare (List.map fst with_faces)
    |> List.map (fun faces ->
      (faces, List.filter_map (fun (f, way) -> if f = faces then Some way else None) with_faces))
    |> Iarray.of_list
  ;;

  let to_int t = t
  let shape t = t lsr bits_of_turns
  let of_int i = if i >= 0 && shape i < Iarray.length shapes then Some i else None
  let face t i = Iarray.get (fst (Iarray.get shapes (shape t))) i
  let quarters t i = (t lsr (2 * i)) land 3

  let press t i =
    let all = 3 lsl (2 * i) in
    t land lnot all lor (((quarters t i + 1) land 3) lsl (2 * i))
  ;;

  let is_same a b = shape a = shape b
  let lit t = reached (fun i -> ends_of (face t i) ~quarters:(quarters t i))
  let is_solved t = lit t = all

  let cell t i =
    { face = face t i; quarters = quarters t i; is_lit = (lit t lsr i) land 1 = 1 }
  ;;

  let turns_to t i ends =
    let rec go n =
      if ends_of (face t i) ~quarters:((quarters t i + n) land 3) = ends then n else go (n + 1)
    in
    go 0
  ;;

  let solution t =
    List.map
      (fun way ->
        List.concat_map
          (fun i -> List.init (turns_to t i (Iarray.get way i)) (fun _ -> i))
          (List.init cells Fun.id))
      (snd (Iarray.get shapes (shape t)))
    |> List.fold_left
         (fun best way ->
           match best with
           | Some best when List.compare_lengths best way <= 0 -> Some best
           | Some _ | None -> Some way)
         None
    |> Option.get
  ;;

  (* All panels are about as much work. *)
  let make rng =
    let shape = Random.State.int rng (Iarray.length shapes) in
    let rec turned () =
      let turns = Random.State.bits rng land ((1 lsl bits_of_turns) - 1) in
      let t = (shape lsl bits_of_turns) lor turns in
      let work = List.length (solution t) in
      if work >= 10 && work <= 14 then t else turned ()
    in
    turned ()
  ;;
end :
  S)
