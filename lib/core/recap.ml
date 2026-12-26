(** What players read between two games. *)

open struct
  let count n what = Printf.sprintf "%d %s%s" n what (if n = 1 then "" else "s")
end

(** How the game ended, for the player and for all. *)
let result ({ result; _ } : Standing.t) =
  let ({ fate; escaped; infected; left_behind; catches } : Game.result) = result in
  let caught = infected + left_behind in
  let you =
    match fate with
    | Escaped -> "You escaped!"
    | Infected -> "You were infected."
    | Left_behind -> "The time is up, and you are still inside."
    | First_zombie when escaped = 0 -> "Nobody got away from you!"
    | First_zombie when caught = 0 -> "They all got away."
    | First_zombie -> "Some got away from you."
  in
  [ you;
    Printf.sprintf "%d escaped, %d infected, %d left behind." escaped infected left_behind
  ]
  @ if catches > 0 then [ "You caught " ^ count catches "human" ^ "." ] else []
;;

let score ({ result; round; points; best; _ } : Standing.t) =
  Printf.sprintf
    "Game %d: %s for you. %s"
    round
    (count (Game.points result) "point")
    (if points = 0 && best = 0
     then "Nobody has any yet."
     else if points = best
     then Printf.sprintf "You have %d, the best score!" points
     else Printf.sprintf "You have %d, and the best has %d." points best)
;;

(** What the others do. [waited] is for how many seconds the player has seen this. *)
let others ({ here; ready; starts_in; _ } : Standing.t) ~waited =
  if here = 0
  then "This was only practice."
  else if here = 1
  then "Everyone else left. Others can still join this game."
  else (
    let start =
      match starts_in with
      | None -> ""
      | Some seconds -> Printf.sprintf ", starting in %d s" (Int.max 0 (seconds - waited))
    in
    Printf.sprintf "%d of %d want to play again%s." ready here start)
;;
