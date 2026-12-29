(** What players read between two games. *)

open struct
  let count n what = Printf.sprintf "%d %s%s" n what (if n = 1 then "" else "s")
end

(** How the game ended for the player. Those who were caught, and then caught someone, are
    zombies like the first one. *)
let title ({ result = { fate; escaped; infected; left_behind; catches }; _ } : Standing.t) =
  match fate with
  | Escaped -> "You escaped!"
  | Infected when catches = 0 -> "They got you!"
  | Left_behind -> "Trapped!"
  | (Infected | First_zombie) when escaped = 0 -> "None got out!"
  | First_zombie when infected + left_behind = 0 -> "They all got out"
  | Infected | First_zombie -> "Some got out"
;;

(** Whether that is good news. *)
let is_won ({ result; _ } : Standing.t) =
  match result.fate with
  | Escaped -> true
  | Left_behind -> false
  | Infected -> result.catches > 0 && result.escaped = 0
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

(** The points of this game, and what for. *)
let gain ({ result; _ } : Standing.t) =
  let why =
    match (result.fate, result.catches) with
    | Escaped, _ -> "you got out"
    | (Infected | First_zombie), 1 -> "you caught one"
    | (Infected | First_zombie), catches when catches > 0 ->
      Printf.sprintf "you caught %d" catches
    | First_zombie, _ -> "catch them"
    | (Infected | Left_behind), _ -> "escape or catch"
  in
  Printf.sprintf "+%d: %s" (Game.points result) why
;;

(** The points of all games. After the first one, there is nothing to add for who leads. *)
let total ({ round; points; best; _ } : Standing.t) =
  if best = 0 || (points = best && round = 1)
  then None
  else (
    let yours = "You have " ^ count points "point" in
    Some (if points = best then yours ^ ", the most!" else Printf.sprintf "%s, the best has %d" yours best))
;;
