(** A game for those who have never played: a single floor, always the same, with one thing to
    do after the other. A zombie walks along behind a glass wall. *)

open struct
  let rows =
    [| "##################";
       "#Z.........#.....#";
       "#==========#.....E";
       "#..........S.....#";
       "#@.........#.....#";
       "#.....G....#.....#";
       "#..........#.....#";
       "##################"
    |]
  ;;

  let width = String.length rows.(0)
  let height = Array.length rows

  let level =
    Level.init ~width ~height ~floors:1 (fun { x; y; _ } ->
      match rows.(y).[x] with
      | '#' -> Wall
      | '=' -> Glass
      | 'S' -> Shelf
      | 'G' -> Generator
      | 'E' -> Exit
      | _ -> Empty)
  ;;

  let find letter : Level.pos =
    let y = Option.get (Array.find_index (fun row -> String.contains row letter) rows) in
    { x = String.index rows.(y) letter; y; z = 0 }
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
      number_of_floor = 1;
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
  | Get_out

let steps = [ Walk; Go_to_generator; Repair; Drop_shelf; Get_out ]

let step (game : Game.t) =
  let pos = Option.value (place game player) ~default:start in
  if game.still_needed = 0
  then (
    let is_standing (shelf : Game.shelf) = shelf.state = Standing in
    if pos.x <= door.x && Iarray.exists is_standing game.shelves then Drop_shelf else Get_out)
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

(** What to tell the player, whether they have a keyboard or only their fingers. *)
let explain step ~(repair : Game_t.repair) ~has_fingers =
  let with_ ~keys ~fingers = if has_fingers then fingers else keys in
  match step with
  | Walk ->
    with_
      ~keys:"Hold the arrows, or WASD, to walk."
      ~fingers:"Put a finger down and drag it to walk."
  | Go_to_generator ->
    "The exit is shut until a generator runs. Follow the arrow, and stand next to it."
  | Repair ->
    (match repair with
     | `Breakers ->
       with_ ~keys:"SPACE" ~fingers:"FLIP"
       ^ " flips the breaker on your side, and those around the corners. Light all the lamps. \
          A wrong one makes a noise that every zombie hears."
     | `Panels ->
       with_ ~keys:"Click the wires, or press 1 to 9," ~fingers:"Tap the wires"
       ^ " to bring the current from the left to the right. There is another panel on the \
          other side.")
  | Drop_shelf ->
    "The exit is open. Go to the doorway, and "
    ^ with_ ~keys:"press SPACE" ~fingers:"tap DROP SHELF"
    ^ ": you can climb over a shelf, zombies can't."
  | Get_out ->
    "Run for the daylight! Zombies like the one behind the glass only have to touch you once."
;;
