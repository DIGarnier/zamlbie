(** A game for those who have never played: always the same, with one thing to do after the
    other. A zombie walks along behind a glass wall, and the exit is downstairs, as in all
    games. Another one guards it, but doesn't move. *)

open struct
  let upstairs =
    [| "##################";
       "#Z.........#.....#";
       "#==========#.....#";
       "#..........S...v.#";
       "#@.........#.....#";
       "#.....G....#.....#";
       "#..........#.....#";
       "##################"
    |]
  ;;

  let downstairs =
    [| "###########E######";
       "########.........#";
       "########.........#";
       "########...Z...^.#";
       "########.........#";
       "########.........#";
       "##################";
       "##################"
    |]
  ;;

  let storeys = [| downstairs; upstairs |]
  let width = String.length upstairs.(0)
  let height = Array.length upstairs
  let floors = Array.length storeys

  let level =
    Level.init ~width ~height ~floors (fun { x; y; z } ->
      match storeys.(z).(y).[x] with
      | '#' -> Wall
      | '=' -> Glass
      | 'S' -> Shelf
      | 'G' -> Generator
      | 'E' -> Exit
      | '^' -> Stairs_up
      | 'v' -> Stairs_down
      | _ -> Empty)
  ;;

  let find ?(z = 1) letter : Level.pos =
    let rows = storeys.(z) in
    let y = Option.get (Array.find_index (fun row -> String.contains row letter) rows) in
    { x = String.index rows.(y) letter; y; z }
  ;;

  let start = find '@'
  and door = find 'S'

  let zombie = 1
  let guard = 2
end

let rules repair =
  let config =
    { Rules.default_config with
      width;
      height;
      number_of_floor = floors;
      staircases_per_floor = 0;
      time_limit = 600;
      repair
    }
  in
  match Rules.validate config with
  | Ok rules -> rules
  | Error reason -> failwith reason
;;

(** Whoever learns. *)
let player = 0

let game repair () =
  Game.make_unsafe
    ~seed:7
    ~have_flares:false
    (rules repair)
    level
    [ { id = player; role = Human; pos = start };
      { id = zombie; role = Zombie; pos = find 'Z' };
      { id = guard; role = Zombie; pos = find ~z:0 'Z' }
    ]
;;

open struct
  let place (game : Game.t) id =
    List.find_map
      (fun ({ id = other; pos; _ } : Game.player) -> if id = other then Some pos else None)
      game.players
  ;;
end

(** Where zombies go. The first one stays as close as the glass lets it. *)
let zombie_moves game id : Game.move option =
  match (place game player, place game id) with
  | Some human, Some pos when id = zombie ->
    Some (if human.x > pos.x then `Right else if human.x < pos.x then `Left else `Down)
  | _ -> None
;;

(** What comes next. *)
type step =
  | Walk
  | Go_to_generator
  | Repair
  | Drop_shelf
  | Go_down
  | Throw_flare
  | Wait_for_light
  | Get_out

let steps =
  [ Walk; Go_to_generator; Repair; Drop_shelf; Go_down; Throw_flare; Wait_for_light; Get_out ]
;;

let step (game : Game.t) =
  let pos = Option.value (place game player) ~default:start in
  if game.still_needed = 0
  then (
    let is_standing (shelf : Game.shelf) = shelf.state = Standing in
    if pos.z < start.z
    then
      if List.mem player game.with_flare
      then Throw_flare
      else if List.exists (fun (flare : Game.flare) -> flare.lights_at > game.ticks) game.flares
      then Wait_for_light
      else Get_out
    else if pos.x <= door.x && Iarray.exists is_standing game.shelves
    then Drop_shelf
    else Go_down)
  else if Iarray.exists
            (fun ({ place; _ } : Game.generator) ->
              (* They may be on their way around it. *)
              Int.max (abs (pos.x - place.x)) (abs (pos.y - place.y)) = 1)
            game.generators
  then Repair
  else if abs (pos.x - start.x) + abs (pos.y - start.y) >= 2
  then Go_to_generator
  else Walk
;;

(** They only get their flare in front of the zombie it is for, and another one if they waited
    until it could see again. *)
let help (game : Game.t) =
  match place game player with
  | Some { z; _ } when z < start.z && game.flares = [] && not (Game.is_blind game guard) ->
    Game.give_flare game player
  | Some _ | None -> game
;;

(** What to tell the player, whether they have a keyboard or only their fingers. [can_act] is
    whether the space bar would do something, and [is_open] whether they are at a panel. *)
let explain step ~(repair : Game_t.repair) ~has_fingers ~can_act ~is_open =
  let with_ ~keys ~fingers = if has_fingers then fingers else keys in
  match step with
  | Walk ->
    with_
      ~keys:"Hold the arrows or WASD to walk"
      ~fingers:"Drag a finger to walk"
  | Go_to_generator ->
    "Go to the generator: it opens the exit"
  | Repair when not can_act ->
    (match repair with
     | `Breakers -> "Stand right beside the generator, not at its corner"
     (* These sides are drawn from the seed of the game above. *)
     | #Panel.kind -> "It has a panel above and one below. Stand right there")
  | Repair ->
    Repair.explain repair ~has_fingers ~is_open
  | Drop_shelf when not can_act -> "Stand right beside the green shelf"
  | Drop_shelf ->
    with_ ~keys:"SPACE" ~fingers:"BLOCK"
    ^ " makes this shelf fall. It stops zombies, but not you"
  | Go_down -> "The exits are on floor 1: walk onto the stairs"
  | Throw_flare when not can_act -> "A zombie guards the exit. Go closer to the exit"
  | Throw_flare ->
    "A zombie guards the exit. "
    ^ with_ ~keys:"SPACE throws your flare there" ~fingers:"FLARE throws your flare there"
  | Wait_for_light -> "Wait! Zombies in the orange go blind when it lights"
  | Get_out -> "It is blind and can't catch you. Run for the daylight!"
;;
