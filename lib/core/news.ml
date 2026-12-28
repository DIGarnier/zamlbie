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
     | Some _ | None -> Some "You escaped! Watch the others")
  | Playing, None, Human ->
    Some "HUMAN: repair, then get out"
  | Playing, None, Zombie -> Some "ZOMBIE: catch them all"
  | Playing, Some before, _ ->
    let was = Scene.status before in
    if role <> (Scene.player before).role
    then Some "Caught! You are a ZOMBIE now"
    else if status.catches > was.catches
    then Some "You caught one!"
    else if status.needed < was.needed
    then
      Some
        (match (status.needed, role) with
         | 0, Human -> "The exits are open. Run!"
         | 0, Zombie -> "The exits are open. Stop them!"
         | needed, Human -> "One works! " ^ count needed ^ " to go"
         | needed, Zombie -> Printf.sprintf "They repaired one. %d to go" needed)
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
        | Dark, Up -> Some "above"
        | Dark, Down -> Some "below"
        | Dark, Left -> Some "left"
        | Dark, Right -> Some "right")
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
       | Breaker (Theirs _) -> "Someone else is pulling it"
       | Breaker Idle | Panel _ | No_task -> "SPACE pulls the breaker")
  | Playing, Human, Some Open_panel -> Some "SPACE opens the panel"
  | Playing, Human, Some _ -> Some "SPACE drops shelf"
  | Playing, Human, None ->
    if under = Daylight
    then Some (Printf.sprintf "Safe here, out in %d s" countdown)
    else (
      match generator scene with
      | Some (lamps, _) when needed > 0 -> Some ("Dark: " ^ String.concat ", " (dark lamps))
      | None when is_near scene sides ~what:(( = ) Scene.Exit_closed) ->
        Some (Printf.sprintf "Exit shut: fix %d" needed)
      | Some _ | None -> None)
;;

(** What a few words are about, for them to stand out. *)
type tone =
  | Plain
  | Danger
  | Way_out
  | Notice

open struct
  let time ({ seconds_left; _ } : View.status) =
    Printf.sprintf "%d:%02d" (seconds_left / 60) (seconds_left mod 60)
  ;;
end

(** How things are for the player, in as few words as can be. *)
let labels scene =
  let ({ stage; needed; _ } as status : View.status) = Scene.status scene in
  let time = (Danger, time status)
  and floor = (Plain, Printf.sprintf "Floor %d" (Scene.floor scene + 1)) in
  match (stage, (Scene.player scene).role) with
  | Waiting, _ -> [ (Plain, "Waiting for others") ]
  | Watching, _ -> [ time; (Way_out, "You escaped") ]
  | Playing, Human ->
    [ time; (Plain, "Human"); floor;
      (if needed = 0 then (Way_out, "Get out") else (Plain, Printf.sprintf "Fix %d" needed))
    ]
  | Playing, Zombie ->
    [ time; (Danger, "Zombie"); floor;
      (if needed = 0 then (Danger, "Exits open") else (Plain, Printf.sprintf "%d to fix" needed))
    ]
;;

(** Where the player should go, with the words to put on that side of them. Nowhere for a human
    who is at a generator to repair, or has a route to follow on the floor, unless there is a
    staircase to look for. *)
let way scene =
  let { View.stage; hint; needed; _ } = Scene.status scene in
  match (stage, hint) with
  | Playing, Some _
    when (Scene.player scene).role = Human && needed > 0 && Option.is_some (generator scene) ->
    None
  | Playing, Some (Straight, _, _) when Scene.has_route scene -> None
  | Playing, Some (way, dx, dy) ->
    (* The arrow is towards the stairs, so "up" next to it could be about the arrow. *)
    let floor by = Some (Printf.sprintf "Floor %d" (Scene.floor scene + 1 + by)) in
    let floor =
      match (way : View.way) with
      | Straight -> None
      | By_stairs_up -> floor 1
      | By_stairs_down -> floor (-1)
    in
    let tone, words =
      match ((Scene.player scene).role, floor) with
      | Human, None -> (Way_out, "Go")
      | Human, Some floor -> (Way_out, floor)
      | Zombie, None -> (Notice, "Noise")
      | Zombie, Some floor -> (Notice, "Noise\n" ^ floor)
    in
    Some (tone, words ^ " " ^ arrow ~dx ~dy, (dx, dy))
  | (Waiting | Watching | Playing), _ -> None
;;

open struct
  (* The same with more words, for a single line. *)
  let status scene =
    let ({ stage; needed; hint; _ } as status : View.status) = Scene.status scene in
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
    let time = time status in
    let who role = Printf.sprintf "%s %s, floor %d" time role (Scene.floor scene + 1) in
    match (stage, (Scene.player scene).role) with
    | Waiting, _ -> [ "Waiting for other players" ]
    | Watching, _ -> [ time; "You escaped! Someone is still inside" ]
    | Playing, Human ->
      [ who "HUMAN"; towards (if needed = 0 then "Get out" else "Repair " ^ count needed) ]
    | Playing, Zombie ->
      [ who "ZOMBIE"; (if needed = 0 then "Exits open" else count needed ^ " to fix") ]
      @ Option.fold where ~none:[] ~some:(fun where -> [ "Noise: " ^ where ])
  ;;
end

(** All of it, in a line that fits in a usual terminal. The [plan] that is shown says what to do
    in a panel. *)
let status_line ?(plan : Plan.t option) scene =
  let advice =
    match plan with
    | Some (Panel _) -> None
    | Some (Breakers _) | None -> advice scene
  in
  String.concat " | " (status scene @ Option.to_list advice)
