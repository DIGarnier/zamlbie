(* Tests of the pure part of the server: settings, levels, visibility, game rules
   and match lifecycle. Random cases are drawn from a fixed seed. *)

open Zamlbie

let failf fmt = Printf.ksprintf failwith fmt
let check name condition = if not condition then failf "check failed: %s" name
let rng = Random.State.make [| 42 |]
let int bound = Random.State.int rng bound
let default = Config.default_game_config

let rules config =
  match Rules.validate config with
  | Ok rules -> rules
  | Error reason -> failf "unexpectedly invalid: %s" reason
;;

let random_config () =
  { default with
    width = 1 + int 15;
    height = 3 + int 15;
    number_of_floor = 1 + int 3;
    walls_per_floor = int 60;
    staircases_per_floor = int 6;
    window_probability = Random.State.float rng 1.;
    human_view_radius = int 25;
    zombie_view_radius = int 25;
    max_player_count = 1 + int 3
  }
;;

(* A level drawn as text would need a parser; a generated one without walls is
   enough for hand-written cases. *)
let open_field = { default with walls_per_floor = 0; staircases_per_floor = 0 }

let test_rules () =
  let refused name config =
    check name (Result.is_error (Rules.validate config))
  in
  check "default settings are valid" (Result.is_ok (Rules.validate default));
  refused "no width" { default with width = 0 };
  refused "no room for stairs" { default with height = 2 };
  refused "huge map" { default with width = max_int; height = max_int };
  refused "too many cells" { default with width = 500; height = 500; number_of_floor = 5 };
  refused "no players" { default with max_player_count = 0 };
  refused "more players than cells"
    { default with width = 3; height = 3; max_player_count = 10 };
  refused "no tick" { default with tick_delta = 0. };
  refused "nan tick" { default with tick_delta = nan };
  refused "negative radius" { default with human_view_radius = -1 };
  refused "impossible probability" { default with window_probability = 7. }
;;

let positions (level : Level.t) =
  List.concat
    (List.init level.floors (fun z ->
       List.concat
         (List.init level.height (fun y ->
            List.init level.width (fun x -> { Level.x; y; z })))))
;;

let test_levels () =
  for _ = 1 to 2000 do
    let config = random_config () in
    let level = Level.generate ~rng (rules config) in
    let spawns = Level.spawns ~rng level config.max_player_count in
    check "a spawn per player" (List.length spawns = config.max_player_count);
    check
      "distinct spawns"
      (List.length (List.sort_uniq compare spawns) = config.max_player_count);
    List.iter
      (fun pos -> check "spawns are empty" (Level.tile level pos = Empty && pos.z = 0))
      spawns;
    List.iter
      (fun pos ->
        match Level.tile level pos with
        | Stairs_up | Stairs_down ->
          let arrival = Level.follow_stairs level pos in
          check "stairs change floor" (abs (arrival.z - pos.z) = 1);
          check "stairs lead to an empty cell" (Level.tile level arrival = Empty)
        | Empty | Wall | Glass | Outside ->
          check "no stairs, no move" (Level.follow_stairs level pos = pos))
      (positions level)
  done
;;

(* Cells are found where they were put, and nowhere else. *)
let test_get () =
  let tiles = [| Level.Empty; Wall; Glass; Stairs_up; Stairs_down |] in
  for _ = 1 to 200 do
    let width = 1 + int 5
    and height = 1 + int 5
    and floors = 1 + int 3 in
    let tile_at { Level.x; y; z } = tiles.((x + (2 * y) + (3 * z)) mod 5) in
    let level = Level.init ~width ~height ~floors tile_at in
    for x = -2 to width + 1 do
      for y = -2 to height + 1 do
        for z = -2 to floors + 1 do
          let on_map = x >= 0 && x < width && y >= 0 && y < height && z >= 0 && z < floors in
          let expected = if on_map then tile_at { x; y; z } else Outside in
          check "tile" (Level.get level ~x ~y ~z = expected)
        done
      done
    done
  done
;;

(* The rays, written the obvious way. *)
let naive_visible (level : Level.t) ~(from : Level.pos) ~radius =
  let width = level.width
  and height = level.height in
  let rec cast angle step energy seen =
    let along f = int_of_float (floor ((0.5 *. float step *. f angle) +. 0.5)) in
    let x = from.x + along cos
    and y = from.y + along sin in
    if energy < 0 || x < -1 || y < -1 || x > width || y > height
    then seen
    else (
      let energy =
        match Level.tile level { from with x; y } with
        | Wall -> -1
        | Glass when energy <= 1 -> -1
        | Glass -> energy - 2
        | Empty | Stairs_up | Stairs_down | Outside -> energy - 1
      in
      cast angle (step + 1) energy ((x, y) :: seen))
  in
  List.init 32 (fun i -> cast (2. *. Float.pi *. float i /. 32.) 0 radius [])
  |> List.concat
  |> List.sort_uniq compare
;;

let test_views () =
  for _ = 1 to 500 do
    let config = random_config () in
    let rules = rules config in
    let level = Level.generate ~rng rules in
    let walkable =
      List.filter (fun pos -> Level.walkable (Level.tile level pos)) (positions level)
      |> Array.of_list
    in
    let players =
      List.init 5 (fun id ->
        let role = if int 2 = 0 then `Human else `Zombie in
        { Game.id; role; pos = walkable.(int (Array.length walkable)) })
    in
    let game = Game.make_unsafe rules level players in
    (* One [Visibility.t] for all, as in a match. *)
    let visibility = Visibility.create rules in
    List.iter
      (fun ({ id; role; pos } : Game.player) ->
        let view = Option.get (Game.view game visibility id) in
        let radius =
          match role with
          | `Human -> config.human_view_radius
          | `Zombie -> config.zombie_view_radius
        in
        let cells =
          List.map (fun (e : Game_t.entity) -> (e.x + pos.x, e.y + pos.y)) view
        in
        check
          "exactly one entity per visible cell"
          (List.sort compare cells = naive_visible level ~from:pos ~radius);
        let ids = List.map (fun (e : Game_t.entity) -> e.id) view in
        check
          "distinct ids"
          (List.length (List.sort_uniq compare ids) = List.length ids);
        let self = List.find (fun (e : Game_t.entity) -> e.x = 0 && e.y = 0) view in
        check "players see themselves" (self.id = id && self.entity_type = `Player role))
      players;
    check "no view for strangers" (Game.view game visibility 99 = None)
  done
;;

let player id role x y = { Game.id; role; pos = { x; y; z = 0 } }

let test_game () =
  let rules = rules { open_field with time_limit = 10 } in
  let level = Level.generate ~rng rules in
  let game = Game.make_unsafe rules level [ player 1 `Zombie 0 0; player 2 `Human 1 0 ] in
  let still _ = None in
  let role (game : Game.t) id =
    (List.find (fun (p : Game.player) -> p.id = id) game.players).role
  in
  check "nobody wins yet" (Game.winner game ~elapsed:9.9 = None);
  check "humans win on time" (Game.winner game ~elapsed:10. = Some `Human);
  check "zombies don't infect neighbours" (role (Game.step game ~moves:still) 2 = `Human);
  let moved = Game.step game ~moves:(fun id -> if id = 1 then Some `Right else None) in
  check "zombies infect humans they reach" (role moved 2 = `Zombie);
  check "zombies win" (Game.winner moved ~elapsed:0. = Some `Zombie);
  check "even at the last moment" (Game.winner moved ~elapsed:10. = Some `Zombie);
  check "a game is immutable" (role game 2 = `Human);
  let against_edge = Game.step game ~moves:(fun _ -> Some `Up) in
  check "the map has an edge" (against_edge.players = game.players);
  let started = Game.start ~rng rules [ 5; 6; 7 ] in
  let zombies = List.filter (fun (p : Game.player) -> p.role = `Zombie) in
  check "one zombie to start with" (List.length (zombies started.players) = 1)
;;

(* Random walks through the lifecycle, checked against what each state promises. *)
let test_lifecycle () =
  let won = ref 0
  and abandoned = ref 0 in
  for _ = 1 to 3000 do
    let config = { (random_config ()) with max_player_count = 1 + int 4; time_limit = 20 } in
    let seats = config.max_player_count in
    let config = if config.width < 2 then { config with width = 2 } else config in
    let random_id () = int 6 in
    let in_match (t : Lifecycle.t) id =
      match t.phase with
      | Lobby players -> List.mem id players
      | Running game -> List.exists (fun (p : Game.player) -> p.id = id) game.players
      | Over _ -> false
    in
    let check_state (t : Lifecycle.t) =
      match t.phase with
      | Lobby players ->
        check "lobbies have a free seat" (List.length players < seats);
        check "no duplicates" (List.sort_uniq compare players = List.sort compare players)
      | Running game ->
        let count = List.length game.players in
        check "running games have players" (count > 0 && count <= seats)
      | Over _ -> ()
    in
    let step (t : Lifecycle.t) elapsed =
      let before = t.phase in
      let id = random_id () in
      let t' =
        match int 6 with
        | 0 | 1 ->
          (match (Lifecycle.join ~rng t id, before) with
           | Ok t', Lobby _ ->
             check "joined" (in_match t' id);
             t'
           | Error Already_started, Running _ | Error Finished, Over _ -> t
           | _ -> failwith "wrong answer to join")
        | 2 ->
          let t' = Lifecycle.leave t id in
          check "left" (not (in_match t' id));
          t'
        | 3 when int 20 = 0 -> Lifecycle.expire t
        | _ ->
          let moves _ = Some (List.nth [ `Up; `Down; `Left; `Right ] (int 4)) in
          Lifecycle.tick t ~moves ~elapsed
      in
      (match (before, t'.phase) with
       | Lobby _, (Lobby _ | Running _ | Over Abandoned)
       | Running _, (Running _ | Over _) -> ()
       | Over a, Over b -> check "over is final" (a = b)
       | Lobby _, Over (Won _) | Running _, Lobby _ | Over _, (Lobby _ | Running _) ->
         failwith "impossible transition");
      check_state t';
      t'
    in
    let rec go t elapsed =
      if elapsed > 40
      then t
      else go (step t (float elapsed)) (elapsed + 1)
    in
    match (go (Lifecycle.create (rules config)) 0).phase with
    | Over (Won _) -> incr won
    | Over Abandoned -> incr abandoned
    | Lobby _ | Running _ -> ()
  done;
  check "both ends were explored" (!won > 100 && !abandoned > 100)
;;

let test_protocol () =
  let update = Protocol.Update { game_id = 3; entities = [] } in
  let is_invalid = function
    | Protocol.Invalid _ -> true
    | Event _ | Ignored -> false
  in
  (match Protocol.(decode Joining (encode (Joined 7))) with
   | Event (Joined 7) -> ()
   | _ -> failwith "Joined");
  (match Protocol.(decode Playing (encode update)) with
   | Event (Update { game_id = 3; entities = [] }) -> ()
   | _ -> failwith "Update");
  check "no update before joining" (is_invalid Protocol.(decode Joining (encode update)));
  check "no joining twice" (is_invalid Protocol.(decode Playing (encode (Joined 7))));
  check "garbage" (is_invalid Protocol.(decode Playing "{"));
  check "garbage command" (Protocol.decode_command "[1,2" = None);
  check
    "commands"
    (Protocol.(decode_command (encode_command (`Move `Up))) = Some (`Move `Up));
  (* The encoding deployed clients expect. *)
  check "wire format" (Protocol.encode (Joined 7) = {|<"Joined":7>|});
  check "wire format" (Protocol.encode_command (`Move `Up) = {|<"Move":<"Up">>|})
;;

let () =
  test_rules ();
  test_get ();
  test_levels ();
  test_views ();
  test_game ();
  test_lifecycle ();
  test_protocol ();
  print_endline "core: all checks passed"
;;
