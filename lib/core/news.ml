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

open struct
  let sides = [ (0, -1); (0, 1); (-1, 0); (1, 0) ]

  let is_near scene places ~what =
    List.exists
      (fun (x, y) -> Option.fold (Scene.ground scene ~x ~y) ~none:false ~some:what)
      places
  ;;
end

type action =
  | Pull_breaker
  | Open_panel
  | Drop_shelf
  | Lunge

(** What the space bar would do, if anything. *)
let action scene =
  let { View.stage; under; countdown; task; _ } = Scene.status scene in
  match (stage, (Scene.player scene).role) with
  | (Waiting | Watching), _ -> None
  | Playing, Zombie -> if countdown > 0 then None else Some Lunge
  | Playing, Human ->
    (match task with
     | Breaker _ -> Some Pull_breaker
     | Panel _ -> Some Open_panel
     | No_task ->
       if under <> Daylight && is_near scene ((0, 0) :: sides) ~what:(( = ) Scene.Shelf)
       then Some Drop_shelf
       else None)
;;

(** The generator that the player can repair, with the side of it that they are on. *)
let generator scene =
  List.find_map
    (fun side ->
      match Scene.ground scene ~x:(-Sides.dx side) ~y:(-Sides.dy side) with
      | Some (Generator { lamps }) when not (Sides.works lamps) -> Some (lamps, side)
      | Some _ | None -> None)
    Sides.all
;;

(** What to show of it up close. *)
let plan scene ~board ~now : Plan.t option =
  match (Board.look board ~now, (Scene.status scene).task, generator scene) with
  | Some look, _, _ -> Some (Panel look)
  | None, Breaker pull, Some (lamps, side) -> Some (Breakers { lamps; side; pull })
  | None, _, _ -> None
;;

open struct
  let dark lamps =
    List.filter_map
      (fun (side : Sides.side) ->
        match (Sides.get lamps side, side) with
        | (No_lamp | Lit), _ -> None
        | Dark, Up -> Some "the side above"
        | Dark, Down -> Some "the side below"
        | Dark, Left -> Some "the left side"
        | Dark, Right -> Some "the right side")
      Sides.all
  ;;
end

(** What the player is doing, or could do, where they are now. *)
let advice scene =
  let is_barricade : Scene.ground -> bool = function
    | Barricade _ -> true
    | _ -> false
  in
  let { View.stage; needed; under; countdown; scent; task; _ } = Scene.status scene in
  match (stage, (Scene.player scene).role, action scene) with
  | (Waiting | Watching), _, _ -> None
  | Playing, Zombie, action ->
    (match scent with
     | _ when is_near scene sides ~what:is_barricade -> Some "Breaking it"
     | Some (Straight, _) -> Some "You smell a human"
     | Some (By_stairs_up, _) -> Some "You smell a human upstairs"
     | Some (By_stairs_down, _) -> Some "You smell a human downstairs"
     | None when Option.is_none action -> Some (Printf.sprintf "Lunge in %d s" countdown)
     | None -> Some "SPACE lunges")
  | Playing, Human, Some Pull_breaker ->
    Some
      (match task with
       | Breaker (Mine _) -> "Stay there!"
       | Breaker (Theirs _) -> "Someone else is pulling this one"
       | Breaker Idle | Panel _ | No_task -> "SPACE pulls this breaker")
  | Playing, Human, Some Open_panel -> Some "SPACE opens the panel"
  | Playing, Human, Some _ -> Some "SPACE drops shelf"
  | Playing, Human, None ->
    if under = Daylight
    then Some (Printf.sprintf "Safe here, out in %d s" countdown)
    else (
      match generator scene with
      | Some (lamps, _) when needed > 0 -> Some ("Still dark: " ^ String.concat ", " (dark lamps))
      | Some _ | None -> None)
;;

(** How things are for the player, in a few parts. *)
let status scene =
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
  match (stage, (Scene.player scene).role) with
  | Waiting, _ -> [ "Waiting for other players" ]
  | Watching, _ -> [ time; "You escaped! Someone is still inside" ]
  | Playing, Human ->
    [ who "HUMAN"; towards (if needed = 0 then "Get out" else "Repair " ^ count needed) ]
  | Playing, Zombie ->
    [ who "ZOMBIE"; (if needed = 0 then "Exits open" else count needed ^ " left") ]
    @ Option.fold where ~none:[] ~some:(fun where -> [ "Noise: " ^ where ])
;;

(** All of it, in a line that fits in a usual terminal. The [plan] that is shown says what to do
    in a panel. *)
let status_line ?(plan : Plan.t option) scene =
  let advice =
    match plan with
    | Some (Panel _) -> None
    | Some (Breakers _) | None -> advice scene
  in
  String.concat " | " (status scene @ Option.to_list advice)
