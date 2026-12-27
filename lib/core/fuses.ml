(** Nine fuses to light. Pressing one flips it, and those next to it. *)

open Puzzle

include (struct
  (* A bit for each, which is 1 if it is lit. *)
  type t = int

  let title = "Light them all"
  let how = "A fuse also flips those next to it. Light all of them."
  let has_ends = false
  let all_lit = (1 lsl cells) - 1
  let to_int t = t
  let of_int i = if i >= 0 && i <= all_lit then Some i else None
  let is_solved t = t = all_lit

  let flipped_by i =
    let x = i mod size
    and y = i / size in
    let bit x y = if x < 0 || y < 0 || x >= size || y >= size then 0 else 1 lsl ((y * size) + x) in
    bit x y lor bit (x - 1) y lor bit (x + 1) y lor bit x (y - 1) lor bit x (y + 1)
  ;;

  let press t i = t lxor flipped_by i

  (* Each set of fuses is a number too, and there is only one that lights them all. *)
  let members set = List.filter (fun i -> (set lsr i) land 1 = 1) (List.init cells Fun.id)
  let press_all t set = List.fold_left press t (members set)

  let solution t =
    let rec find set = if is_solved (press_all t set) then members set else find (set + 1) in
    find 0
  ;;

  let make rng =
    let rec go () =
      let set = Random.State.int rng (all_lit + 1) in
      let count = List.length (members set) in
      if count >= 3 && count <= 4 then press_all all_lit set else go ()
    in
    go ()
  ;;

  let cell t i = { face = Bulb; quarters = 0; is_lit = (t lsr i) land 1 = 1 }
  let is_same _ _ = true
end :
  S)
