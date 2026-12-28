(** What players read between two games. *)

open struct
  let count n what = Printf.sprintf "%d %s%s" n what (if n = 1 then "" else "s")
end

(** How the game ended for the player. *)
let title ({ result = { fate; escaped; infected; left_behind; _ }; _ } : Standing.t) =
  match fate with
  | Escaped -> "You escaped!"
  | Infected -> "Infected!"
  | Left_behind -> "Trapped!"
  | First_zombie when escaped = 0 -> "None got out!"
  | First_zombie when infected + left_behind = 0 -> "They all got away"
  | First_zombie -> "Some got away"
;;

(** Whether that is good news. *)
let is_won ({ result; _ } : Standing.t) =
  match result.fate with
  | Escaped -> true
  | Infected | Left_behind -> false
  | First_zombie -> result.escaped = 0
;;

type group =
  { word : string;
    role : Game.role;  (** At the end. *)
    is_out : bool;
    count : int;
    is_yours : bool  (** The player is one of them. *)
  }

(** What became of the humans. *)
let groups ({ result = { fate; escaped; infected; left_behind; _ }; _ } : Standing.t) =
  let group word role (theirs : Game.fate) count =
    { word; role; is_out = theirs = Escaped; count; is_yours = fate = theirs }
  in
  List.filter
    (fun { count; _ } -> count > 0)
    [ group "Out" Human Escaped escaped;
      group "Infected" Zombie Infected infected;
      group "Trapped" Human Left_behind left_behind
    ]
;;

let catches ({ result = { catches; _ }; _ } : Standing.t) =
  if catches > 0 then Some ("You caught " ^ count catches "human") else None
;;

(** The points of this game. *)
let gain ({ result; _ } : Standing.t) =
  let points = Game.points result in
  if points > 0 then Some ("+" ^ count points "point") else None

(** The points of all games. After the first one, there is nothing to add for who leads. *)
let total ({ round; points; best; _ } : Standing.t) =
  if best = 0 || (points = best && round = 1)
  then None
  else (
    let yours = "You have " ^ count points "point" in
    Some (if points = best then yours ^ ", the most!" else Printf.sprintf "%s, the best has %d" yours best))
;;
