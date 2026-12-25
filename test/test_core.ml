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
  refused "huge radius" { default with human_view_radius = 201 };
  refused "huge zombie radius" { default with zombie_view_radius = 201 };
  refused "no time" { default with time_limit = 0 };
  refused "endless" { default with time_limit = 86_401 };
  refused "too many floors" { default with number_of_floor = 51 };
  refused "too many walls" { default with walls_per_floor = 10_001 };
  refused "too many walls in all" { default with walls_per_floor = 5_000; number_of_floor = 3 };
  refused "too many stairs" { default with staircases_per_floor = 101 };
  refused "slow tick" { default with tick_delta = 61. };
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
    let along f = int_of_float (Float.round (0.5 *. float step *. f angle)) in
    let x = from.x + along cos
    and y = from.y + along sin in
    if energy < 0
       || abs (x - from.x) > 10
       || abs (y - from.y) > 10
       || x < -1
       || y < -1
       || x > width
       || y > height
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
        let role : Game.role = if int 2 = 0 then Human else Zombie in
        { Game.id; role; pos = walkable.(int (Array.length walkable)) })
    in
    let game = Game.make_unsafe rules level players in
    (* One canvas for all, as in a match. *)
    let canvas = Game.canvas () in
    List.iter
      (fun ({ id; role; pos } : Game.player) ->
        let view = Option.get (Game.view game canvas id) in
        let radius =
          match role with
          | Human -> config.human_view_radius
          | Zombie -> config.zombie_view_radius
        in
        let cells = ref [] in
        View.iter view ~f:(fun ~x ~y tile ->
          cells := ((x + pos.x, y + pos.y), tile) :: !cells);
        let compare_cells (a, _) (b, _) = compare a b in
        let positions = List.map fst (List.sort compare_cells !cells) in
        check "each visible cell once" (positions = naive_visible level ~from:pos ~radius);
        check "floor" (View.floor view = pos.z);
        check "view survives sending" (View.(of_string (to_string view)) = Some view);
        let has role' (x, y) =
          List.exists
            (fun (p : Game.player) -> p.role = role' && p.pos = { x; y; z = pos.z })
            players
        in
        List.iter
          (fun ((x, y), tile) ->
            let expected : View.tile =
              if (x, y) = (pos.x, pos.y)
              then (match role with Human -> Human | Zombie -> Zombie)
              else if has Zombie (x, y)
              then Zombie
              else if has Human (x, y)
              then Human
              else (
                match Level.get level ~x ~y ~z:pos.z with
                | Empty -> Floor
                | Wall | Outside -> Wall
                | Glass -> Glass
                | Stairs_up -> Stairs_up
                | Stairs_down -> Stairs_down)
            in
            check "tile shown" (tile = expected))
          !cells)
      players;
    check "no view for strangers" (Game.view game canvas 99 = None)
  done
;;

(* The largest allowed settings must fit in a view. *)
let test_largest_view () =
  let rules =
    rules
      { open_field with
        width = 500;
        height = 500;
        number_of_floor = 1;
        human_view_radius = 200
      }
  in
  let level = Level.empty rules in
  let viewer = { Game.id = 1; role = Human; pos = { x = 250; y = 250; z = 0 } } in
  let game = Game.make_unsafe rules level [ viewer ] in
  let furthest = ref 0 in
  View.iter
    (Option.get (Game.view game (Game.canvas ()) 1))
    ~f:(fun ~x ~y _ -> furthest := max !furthest (max (abs x) (abs y)));
  check "sees as far as allowed" (!furthest = 10)
;;

(* Whoever sees a cell can be seen from it, on open ground. *)
let test_symmetry () =
  for radius = 0 to 12 do
    let config = { open_field with width = 41; height = 41; human_view_radius = radius } in
    let rules = rules { config with number_of_floor = 1 } in
    let viewer = { Game.id = 1; role = Human; pos = { x = 20; y = 20; z = 0 } } in
    let game = Game.make_unsafe rules (Level.empty rules) [ viewer ] in
    let cells = ref [] in
    View.iter
      (Option.get (Game.view game (Game.canvas ()) 1))
      ~f:(fun ~x ~y _ -> cells := (x, y) :: !cells);
    List.iter (fun (x, y) -> check "symmetric" (List.mem (-x, -y) !cells)) !cells
  done
;;

(* One tick, written the obvious way: against walls, windows, stairs, edges and
   players of every floor. *)
let test_steps () =
  let moved = ref 0
  and climbed = ref 0
  and infected = ref 0 in
  for _ = 1 to 500 do
    let config =
      { (random_config ()) with
        width = 1 + int 6;
        height = 3 + int 4;
        max_player_count = 1
      }
    in
    let rules = rules config in
    let level = Level.generate ~rng rules in
    let walkable =
      List.filter (fun pos -> Level.walkable (Level.tile level pos)) (positions level)
      |> Array.of_list
    in
    let players =
      List.init 5 (fun id ->
        let role : Game.role = if int 3 = 0 then Zombie else Human in
        { Game.id; role; pos = walkable.(int (Array.length walkable)) })
    in
    let choices = [| None; Some `Up; Some `Down; Some `Left; Some `Right |] in
    let moves = Array.init 5 (fun _ -> choices.(int 5)) in
    let arrive (p : Game.player) =
      let { Level.x; y; z } = p.pos in
      let x, y =
        match moves.(p.id) with
        | None -> (x, y)
        | Some `Up -> (x, y - 1)
        | Some `Down -> (x, y + 1)
        | Some `Left -> (x - 1, y)
        | Some `Right -> (x + 1, y)
      in
      match Level.get level ~x ~y ~z with
      | Wall | Glass | Outside -> p.pos
      | Empty -> { x; y; z }
      | Stairs_up -> { x; y; z = z + 1 }
      | Stairs_down -> { x; y; z = z - 1 }
    in
    (* Those who start on a staircase take it even if they can't move. *)
    let arrive (p : Game.player) =
      let pos = arrive p in
      if pos = p.pos then Level.follow_stairs level pos else pos
    in
    let game = Game.make_unsafe rules level players in
    let after = (Game.step game ~moves:(fun id -> moves.(id))).players in
    List.iter2
      (fun (p : Game.player) (p' : Game.player) ->
        let pos = arrive p in
        let bitten =
          List.exists (fun (q : Game.player) -> q.role = Zombie && arrive q = pos) players
        in
        check "where a step leads" (p'.id = p.id && p'.pos = pos);
        check "who a step infects" (p'.role = if bitten then Zombie else p.role);
        if pos <> p.pos then incr moved;
        if pos.z <> p.pos.z then incr climbed;
        if p.role <> p'.role then incr infected)
      players
      after
  done;
  check "steps were varied" (!moved > 500 && !climbed > 20 && !infected > 50)
;;

(* Generated levels contain what was asked for, everywhere, and starts are fair. *)
let test_variety () =
  let config = { default with window_probability = 1.; walls_per_floor = 8 } in
  let rules = rules config in
  let area = config.width * config.height in
  let walls = Array.make (area * 3) false
  and starts = Array.make area false
  and zombies = Array.make 2 0 in
  for _ = 1 to 2000 do
    let game = Game.start ~rng rules [ 0; 1 ] in
    let count tile z =
      List.length
        (List.filter
           (fun (pos : Level.pos) -> pos.z = z && Level.tile game.level pos = tile)
           (positions game.level))
    in
    for z = 0 to 1 do
      check "stairs up" (count Stairs_up z = 2);
      check "stairs down" (count Stairs_down (z + 1) = 2)
    done;
    List.iter
      (fun (pos : Level.pos) ->
        match Level.tile game.level pos with
        | Wall | Glass -> walls.((((pos.z * 20) + pos.y) * 20) + pos.x) <- true
        | _ -> ())
      (positions game.level);
    List.iter
      (fun (p : Game.player) ->
        starts.((p.pos.y * 20) + p.pos.x) <- true;
        if p.role = Zombie then zombies.(p.id) <- zombies.(p.id) + 1)
      game.players;
    check "windows" (List.exists (fun pos -> Level.tile game.level pos = Glass) (positions game.level))
  done;
  check "walls anywhere" (Array.for_all Fun.id walls);
  check "starts anywhere" (Array.for_all Fun.id starts);
  check "anyone can be the zombie" (abs (zombies.(0) - 1000) < 150)
;;

let player id (role : Game.role) x y = { Game.id; role; pos = { x; y; z = 0 } }

let test_game () =
  let rules = rules { open_field with time_limit = 10 } in
  let level = Level.generate ~rng rules in
  let game = Game.make_unsafe rules level [ player 1 Zombie 0 0; player 2 Human 1 0 ] in
  let still _ = None in
  let role (game : Game.t) id =
    (List.find (fun (p : Game.player) -> p.id = id) game.players).role
  in
  check "nobody wins yet" (Game.winner game ~elapsed:9.9 = None);
  check "humans win on time" (Game.winner game ~elapsed:10. = Some Human);
  check "zombies don't infect neighbours" (role (Game.step game ~moves:still) 2 = Human);
  let moved = Game.step game ~moves:(fun id -> if id = 1 then Some `Right else None) in
  check "zombies infect humans they reach" (role moved 2 = Zombie);
  check "zombies win" (Game.winner moved ~elapsed:0. = Some Zombie);
  check "even at the last moment" (Game.winner moved ~elapsed:10. = Some Zombie);
  check "a game is immutable" (role game 2 = Human);
  check "humans win if no zombie is left"
    (Game.winner (Game.remove_player game 1) ~elapsed:0. = Some Human);
  let against_edge = Game.step game ~moves:(fun _ -> Some `Up) in
  check "the map has an edge" (against_edge.players = game.players);
  let started = Game.start ~rng rules [ 5; 6; 7 ] in
  let zombies = List.filter (fun (p : Game.player) -> p.role = Zombie) in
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
  let rules = rules open_field in
  let view = Game.waiting_view rules in
  let open Protocol in
  let same phase event =
    check "decoded as encoded" (decode phase (encode event) = Ok event)
  in
  same Joining (Joined 7);
  same Joining (Rejected "Game not found!");
  same Joining (Rejected "");
  same Playing (Update view);
  same Playing (Game_over Human);
  same Playing (Game_over Zombie);
  let refused phase message = check message (Result.is_error (decode phase message)) in
  refused Joining (encode (Update view));
  refused Joining (encode (Game_over Human));
  refused Playing (encode (Joined 7));
  refused Playing (encode (Rejected "no"));
  List.iter (refused Joining) [ ""; "J"; "Jx"; "?" ];
  List.iter (refused Playing) [ ""; "U"; "U\000\001"; "U\000\001\001\007"; "G"; "GX"; "?" ];
  List.iter
    (fun command ->
      check "command" (decode_command (encode_command command) = Some command))
    [ Move `Up; Move `Down; Move `Left; Move `Right; Quit ];
  List.iter (fun text -> check "not a command" (decode_command text = None)) [ ""; "x"; "uu" ];
  (* Random bytes never raise. *)
  for _ = 1 to 20_000 do
    let message = String.init (int 12) (fun i -> if i = 0 then "JRUG".[int 4] else Char.chr (int 9)) in
    ignore (decode Joining message);
    match decode Playing message with
    | Ok (Update view) -> View.iter view ~f:(fun ~x:_ ~y:_ _ -> ())
    | Ok (Game_over _) | Error _ -> ()
  done
;;

(* Domains are filled one after the other, run what they are given, survive a crash, and
   stop when idle, after which they can be started again. *)
let test_domains () =
  Eio_main.run (fun env ->
    Eio.Switch.run (fun sw ->
      let crashes = Atomic.make 0 in
      let domains =
        Domains.create
          ~linger:0.02
          ~sw
          ~domain_mgr:(Eio.Stdenv.domain_mgr env)
          ~clock:(Eio.Stdenv.mono_clock env)
          ~count:3
          ~enough:10
          ~on_crash:(fun _ -> Atomic.incr crashes)
          ()
      in
      let homes loads = List.map (fun load -> Domains.choose_home domains ~load) loads in
      check "filled in order" (homes [ 4; 6; 1; 9; 20; 1 ] = [ 0; 0; 1; 1; 2; 0 ]);
      Domains.release domains 1 ~load:9;
      check "released" (homes [ 9 ] = [ 1 ]);
      let domain_of home =
        let id, resolve = Eio.Promise.create () in
        Domains.run domains home (fun () ->
          Eio.Promise.resolve resolve (Domain.self () :> int));
        Eio.Promise.await id
      in
      let here = (Domain.self () :> int) in
      check "home 0 is here" (domain_of 0 = here);
      let first = domain_of 1 in
      check "home 1 is elsewhere" (first <> here && domain_of 2 <> first);
      Domains.run domains 1 (fun () -> failwith "crash");
      check "survives a crash" (domain_of 1 = first && Atomic.get crashes = 1);
      Eio_unix.sleep 0.3;
      check "stops and starts again" (domain_of 1 <> first)))
;;

let () =
  test_domains ();
  test_rules ();
  test_get ();
  test_levels ();
  test_views ();
  test_largest_view ();
  test_game ();
  test_symmetry ();
  test_steps ();
  test_variety ();
  test_lifecycle ();
  test_protocol ();
  print_endline "core: all checks passed"
;;
