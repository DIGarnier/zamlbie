(** What just happened, in a few words that nobody should miss: views only say how things
    are. *)

open struct
  let count n = if n = 1 then "1 generator" else Printf.sprintf "%d generators" n

  let arrow ~dx ~dy =
    match (dx, dy) with
    | 0, -1 -> "↑"
    | 1, -1 -> "↗"
    | 1, 0 -> "→"
    | 1, 1 -> "↘"
    | 0, 1 -> "↓"
    | -1, 1 -> "↙"
    | -1, 0 -> "←"
    | _ -> "↖"
  ;;
end

(** [before] is the last scene, if there was one. *)
let between (before : Scene.t option) now =
  let role = (Scene.player now).role
  and status = Scene.status now in
  let since =
    match before with
    | Some before when Scene.is_next ~before now -> Some before
    | Some _ | None -> None
  in
  match (status.stage, since, role) with
  | Waiting, _, _ -> None
  | Watching, _, _ ->
    (match before with
     (* They may only be watching someone else. *)
     | Some before when (Scene.status before).stage = Watching -> None
     | Some _ | None -> Some "You escaped! Now watching those who are still inside.")
  | Playing, None, Human ->
    Some "You are HUMAN. Repair generators to open the exits, then get out!"
  | Playing, None, Zombie -> Some "You are the ZOMBIE. Catch the humans!"
  | Playing, Some before, _ ->
    let was = Scene.status before in
    if role <> (Scene.player before).role
    then Some "You were caught! You are a ZOMBIE now: catch the others."
    else if status.catches > was.catches
    then Some "You caught someone!"
    else if status.needed < was.needed
    then
      Some
        (match (status.needed, role) with
         | 0, Human -> "The exits are open. Run!"
         | 0, Zombie -> "The exits are open. Stop them!"
         | needed, Human -> "A generator works! " ^ count needed ^ " to go."
         | needed, Zombie -> Printf.sprintf "They repaired a generator. %d to go." needed)
    else None
;;

(** What the player is doing, or could do, where they are now. *)
let advice scene =
  let sides = [ (0, -1); (0, 1); (-1, 0); (1, 0) ] in
  let is_near what =
    List.exists (fun (x, y) -> Option.fold (Scene.ground scene ~x ~y) ~none:false ~some:what)
  in
  let is_broken : Scene.ground -> bool = function
    | Generator { lamps } -> lamps < View.lamps
    | _ -> false
  and is_barricade : Scene.ground -> bool = function
    | Barricade _ -> true
    | _ -> false
  in
  let { View.stage; needed; under; countdown; scent; _ } = Scene.status scene in
  match (stage, (Scene.player scene).role) with
  | (Waiting | Watching), _ -> None
  | Playing, Zombie ->
    (match scent with
     | _ when is_near is_barricade sides -> Some "Breaking it"
     | Some (Straight, _) -> Some "You smell a human"
     | Some (By_stairs_up, _) -> Some "You smell a human upstairs"
     | Some (By_stairs_down, _) -> Some "You smell a human downstairs"
     | None when countdown > 0 -> Some (Printf.sprintf "Lunge in %d s" countdown)
     | None -> Some "SPACE lunges")
  | Playing, Human ->
    if under = Daylight
    then Some (Printf.sprintf "Safe here, out in %d s" countdown)
    else if is_near (( = ) Scene.Shelf) ((0, 0) :: sides)
    then Some "SPACE drops shelf"
    else if needed > 0 && is_near is_broken sides
    then Some "Repairing"
    else None
;;

(** How things are for the player, in a line that fits in a usual terminal. *)
let status_line scene =
  let ({ stage; needed; hint; seconds_left; _ } : View.status) = Scene.status scene in
  let where =
    Option.map
      (fun (way, dx, dy) ->
        arrow ~dx ~dy
        ^
        match (way : View.way) with
        | Straight -> ""
        | By_stairs_up -> " stairs up"
        | By_stairs_down -> " stairs down")
      hint
  in
  let towards goal = Option.fold where ~none:goal ~some:(fun where -> goal ^ ": " ^ where) in
  let time = Printf.sprintf "%d:%02d" (seconds_left / 60) (seconds_left mod 60) in
  let who role = Printf.sprintf "%s %s, floor %d" time role (Scene.floor scene + 1) in
  let parts =
    match (stage, (Scene.player scene).role) with
    | Waiting, _ -> [ "Waiting for other players" ]
    | Watching, _ -> [ time; "You escaped! Someone is still inside" ]
    | Playing, Human ->
      [ who "HUMAN"; towards (if needed = 0 then "Get out" else "Repair " ^ count needed) ]
    | Playing, Zombie ->
      [ who "ZOMBIE";
        (if needed = 0 then "Exits open" else count needed ^ " left")
      ]
      @ Option.fold where ~none:[] ~some:(fun where -> [ "Noise: " ^ where ])
  in
  String.concat " | " (parts @ Option.to_list (advice scene))
;;
