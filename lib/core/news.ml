(** What just happened, in a few words that nobody should miss: views only say how things
    are. *)

open struct
  let count n = if n = 1 then "1 generator" else Printf.sprintf "%d generators" n

  let sees_fuse scene =
    let is_there = ref false in
    for y = -Scene.reach to Scene.reach do
      for x = -Scene.reach to Scene.reach do
        if Scene.ground scene ~x ~y = Some Fuse_light then is_there := true
      done
    done;
    !is_there
  ;;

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

(** For how many milliseconds it is shown: it is only announced, and what it leads to stays on
    the screen. *)
let duration = 2500

(** Whether they have just been blinded, and don't choose where they go. *)
let is_fleeing scene =
  (Scene.player scene).is_blind
  && float (Scene.status scene).countdown > Rules.(blind_for -. flees_for)
;;

(** [before] is the last scene, if there was one, and [board] the panel that was in front of
    them then. *)
let between ?(board = Board.none) (before : Scene.t option) now =
  let role = (Scene.player now).role
  and status = Scene.status now in
  let since =
    match before with
    | Some before when Scene.is_next ~before now -> Some before
    | Some _ | None -> None
  in
  match (status.stage, since, role) with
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
    else if (Scene.player now).is_blind && not (Scene.player before).is_blind
    then Some "Blinded!"
    else if is_fleeing before && (Scene.player now).is_blind && not (is_fleeing now)
    then Some "Walk again! No catching yet"
    else if (Scene.player before).is_blind && not (Scene.player now).is_blind
    then Some "You can see! Catch them"
    else if role = Human && status.flare = No_flare && was.flare <> No_flare
    then Some "Flare! It lights in 3 s"
    else if role = Zombie && sees_fuse now && not (sees_fuse before)
    then
      Some
        (if status.under = Fuse_light
         then "A flare! Run out of it"
         else "A flare! Keep out of it")
    else if status.needed < was.needed
    then
      Some
        (match (status.needed, role) with
         | 0, Human -> "The exits are open. Run!"
         | 0, Zombie -> "The exits are open. Stop them!"
         | needed, Human -> "One works! " ^ count needed ^ " to go"
         | needed, Zombie -> Printf.sprintf "They repaired one. %d to go" needed)
    else if role = Human && status.needed > 0 && Board.is_left_half_done board status.task
    then Some "It scrambled, and they heard it!"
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
  | Throw_flare
  | Lunge

(** What the space bar would do, if anything. *)
let action scene =
  let { View.stage; under; countdown; task; flare; _ } = Scene.status scene in
  match (stage, (Scene.player scene).role) with
  | Watching, _ -> None
  | Playing, Zombie -> if countdown > 0 then None else Some Lunge
  | Playing, Human ->
    (match task with
     | (Breaker _ | Panel _) when flare = Urgent -> Some Throw_flare
     | Breaker _ -> Some Pull_breaker
     | Panel _ -> Some Open_panel
     | No_task ->
       if under <> Daylight && is_near scene ((0, 0) :: sides) ~what:(( = ) Scene.Shelf)
       then Some Drop_shelf
       else if flare = In_range || flare = Urgent
       then Some Throw_flare
       else None)
;;

(** Whether the space bar is for the panel in front of the player, if there is one. *)
let opens_panel scene = action scene <> Some Throw_flare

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

  (* Panels come in pairs, one in front of the other. Breakers can be on more sides. *)
  let what_is_left lamps =
    match (dark lamps, Sides.with_lamps lamps) with
    | [ (("left" | "right") as side) ], [ _; _ ] -> Printf.sprintf "Fix the %s panel" side
    | [ side ], [ _; _ ] -> "Fix the panel " ^ side
    | [ _; _ ], [ _; _ ] ->
      if Sides.get lamps Up = Dark then "Fix above and below" else "Fix left and right"
    | sides, _ -> "Dark: " ^ String.concat ", " sides
  ;;
end

open struct
  let sees_zombie scene =
    List.exists
      (fun (who : Scene.character) -> who.role = Zombie && not who.is_blind)
      (Scene.characters scene)
  ;;
end

(** What the player is doing, or could do, where they are now. *)
let advice scene =
  let is_barricade : Scene.ground -> bool = function
    | Barricade _ -> true
    | _ -> false
  in
  let { View.stage; needed; under; countdown; scent; task; flare; _ } = Scene.status scene in
  let light scene =
    if is_near scene ((0, 0) :: sides) ~what:(( = ) Scene.Fuse_light)
    then Some "Get out of the flare"
    else if is_near scene sides ~what:(( = ) Scene.Flare_light)
    then Some "The flare keeps you out"
    else None
  in
  match (stage, (Scene.player scene).role, action scene) with
  | Watching, _, _ -> None
  | Playing, Zombie, _ when is_fleeing scene -> Some "You run from the light"
  | Playing, Zombie, _ when Option.is_some (light scene) -> light scene
  | Playing, Zombie, _ when (Scene.player scene).is_blind ->
    Some (Printf.sprintf "You can't catch for %d s" countdown)
  | Playing, Zombie, action ->
    (match scent with
     | _ when is_near scene sides ~what:is_barricade -> Some "Breaking it"
     | Some (Straight, _) -> Some "You smell a human"
     | Some (By_stairs_up, _) -> Some "You smell a human upstairs"
     | Some (By_stairs_down, _) -> Some "You smell a human downstairs"
     | None when Option.is_none action -> Some (Printf.sprintf "Lunge in %d s" countdown)
     | None when is_near scene sides ~what:(( = ) Scene.Daylight) ->
       Some "Daylight keeps you out"
     | None -> Some "SPACE lunges")
  | Playing, Human, Some Pull_breaker ->
    Some
      (match task with
       | Breaker (Mine _) -> "Stay there!"
       | Breaker (Theirs _) -> "Someone else is pulling it"
       | Breaker Idle | Panel _ | No_task -> "SPACE pulls the breaker")
  | Playing, Human, Some Open_panel -> Some "SPACE opens the panel"
  | Playing, Human, Some (Drop_shelf | Lunge) -> Some "SPACE blocks zombies"
  | Playing, Human, Some Throw_flare when needed = 0 -> Some "SPACE lights up the exit"
  | Playing, Human, Some Throw_flare -> Some "SPACE throws your flare"
  | Playing, Human, None ->
    if under = Daylight
    then Some (Printf.sprintf "Safe here, out in %d s" countdown)
    else (
      match generator scene with
      | Some (lamps, _) when needed > 0 -> Some (what_is_left lamps)
      | None when is_near scene sides ~what:(( = ) Scene.Exit_closed) ->
        Some (Printf.sprintf "Exit shut: fix %d" needed)
      | (Some _ | None) when flare = Kept && sees_zombie scene ->
        Some
          (if needed = 0 then "Flares need an exit in sight" else "Flares need a broken generator")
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
  let ({ stage; needed; flare; _ } as status : View.status) = Scene.status scene in
  let time = (Danger, time status)
  and floor = (Plain, Printf.sprintf "Floor %d" (Scene.floor scene + 1)) in
  match (stage, (Scene.player scene).role) with
  | Watching, _ -> [ time; (Way_out, "You escaped") ]
  | Playing, Human ->
    [ time; (Plain, "Human"); floor;
      (if needed = 0 then (Way_out, "Get out") else (Plain, Printf.sprintf "Fix %d" needed))
    ]
    @
      (match flare with
       | No_flare -> []
       | Kept | In_range | Urgent ->
         (* It stands out when the space bar is for it. *)
         let tone = if action scene = Some Throw_flare then Notice else Plain in
         [ (tone, "1 flare") ])
  | Playing, Zombie ->
    [ time; (Danger, "Zombie"); floor;
      (if needed = 0 then (Danger, "Exits open") else (Plain, Printf.sprintf "%d to fix" needed))
    ]
;;

(** Which way a zombie hears noise, with the words to put on that side of them. Humans find
    their way themselves. *)
let noise scene =
  let { View.stage; noise; _ } = Scene.status scene in
  match (stage, noise) with
  | Playing, Some (way, dx, dy) ->
    (* The arrow is towards the stairs, so "up" next to it could be about the arrow. *)
    let floor by = Printf.sprintf "\nFloor %d" (Scene.floor scene + 1 + by) in
    let floor =
      match (way : View.way) with
      | Straight -> ""
      | By_stairs_up -> floor 1
      | By_stairs_down -> floor (-1)
    in
    Some ("Noise" ^ floor ^ " " ^ arrow ~dx ~dy, (dx, dy))
  | (Watching | Playing), _ -> None
;;

open struct
  (* The same with more words, for a single line. *)
  let status scene =
    let ({ stage; needed; noise; _ } as status : View.status) = Scene.status scene in
    let where =
      Option.map
        (fun (way, dx, dy) ->
          arrow ~dx ~dy
          ^
          match (way : View.way) with
          | Straight -> ""
          | By_stairs_up -> " stairs up"
          | By_stairs_down -> " stairs down")
        noise
    in
    let time = time status in
    let who role = Printf.sprintf "%s %s, floor %d" time role (Scene.floor scene + 1) in
    match (stage, (Scene.player scene).role) with
    | Watching, _ -> [ time; "You escaped! Someone is still inside" ]
    | Playing, Human ->
      [ who "HUMAN"; (if needed = 0 then "Get out" else "Repair " ^ count needed) ]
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
