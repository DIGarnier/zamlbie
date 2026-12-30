(** A game for those who have never played: always the same, with one thing to do after the
    other. A zombie walks along behind a glass wall, and the exit is downstairs, as in all
    games. *)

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
       "########.......^.#";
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

  let find letter : Level.pos =
    let y = Option.get (Array.find_index (fun row -> String.contains row letter) upstairs) in
    { x = String.index upstairs.(y) letter; y; z = 1 }
  ;;

  let start = find '@'
  and door = find 'S'

  let zombie = 1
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
      { id = zombie; role = Zombie; pos = find 'Z' }
    ]
;;

open struct
  let place (game : Game.t) id =
    List.find_map
      (fun ({ id = other; pos; _ } : Game.player) -> if id = other then Some pos else None)
      game.players
  ;;
end

(** Where the zombie goes: as close as the glass lets it. *)
let zombie_moves game id : Game.move option =
  match (place game player, place game id) with
  | Some human, Some pos when id <> player ->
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
  | Get_out

let steps = [ Walk; Go_to_generator; Repair; Drop_shelf; Go_down; Get_out ]

let step (game : Game.t) =
  let pos = Option.value (place game player) ~default:start in
  if game.still_needed = 0
  then (
    let is_standing (shelf : Game.shelf) = shelf.state = Standing in
    if pos.z < start.z
    then Get_out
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
  | Drop_shelf ->
    with_ ~keys:"SPACE" ~fingers:"DROP"
    ^ " by the shelf makes it fall. It stops zombies, but not you"
  | Go_down -> "The exits are on floor 1: walk onto the stairs"
  | Get_out ->
    "Run for the daylight!"
;;
