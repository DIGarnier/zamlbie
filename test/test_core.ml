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
    width = 8 + int 10;
    height = 8 + int 10;
    number_of_floor = 1 + int 3;
    map = [| `Rooms; `Maze; `Cave; `Warehouse; `Open; `Mixed |].(int 6);
    staircases_per_floor = int 6;
    window_probability = Random.State.float rng 1.;
    human_view_radius = int 25;
    zombie_view_radius = int 25;
    max_player_count = 1 + int 3
  }
;;

(* A level drawn as text would need a parser; one without walls is enough for hand-written
   cases. *)
let open_field = { default with map = `Open; staircases_per_floor = 0 }

let test_rules () =
  let refused name config =
    check name (Result.is_error (Rules.validate config))
  in
  check "default settings are valid" (Result.is_ok (Rules.validate default));
  refused "too narrow" { default with width = 7 };
  refused "no room for stairs" { default with height = 7 };
  refused "huge map" { default with width = max_int; height = max_int };
  refused "too many cells" { default with width = 200; height = 200; number_of_floor = 2 };
  refused "no players" { default with max_player_count = 0 };
  refused "a crowd" { default with width = 8; height = 8; max_player_count = 17 };
  refused "no tick" { default with tick_delta = 0. };
  refused "nan tick" { default with tick_delta = nan };
  refused "negative radius" { default with human_view_radius = -1 };
  refused "huge radius" { default with human_view_radius = 201 };
  refused "huge zombie radius" { default with zombie_view_radius = 201 };
  refused "no time" { default with time_limit = 0 };
  refused "endless" { default with time_limit = 86_401 };
  refused "too many floors" { default with number_of_floor = 51 };
  refused "too many stairs" { default with staircases_per_floor = 21 };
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

(* The cells of its floor that are [up_to] steps away from [start] at most, without taking any
   staircase: how many there are, and whether one of them is. *)
let near ?(up_to = max_int) (level : Level.t) (start : Level.pos) =
  let is_near = Array.make (level.width * level.height) false
  and count = ref 0 in
  let index ({ x; y; _ } : Level.pos) = (y * level.width) + x in
  let reach pos =
    match Level.tile level pos with
    | (Empty | Shelf) when not is_near.(index pos) ->
      is_near.(index pos) <- true;
      incr count;
      [ pos ]
    | _ -> []
  in
  let next_to (pos : Level.pos) =
    List.concat_map (fun move -> reach (Level.next_to pos move)) [ `Left; `Right; `Up; `Down ]
  in
  let rec spread cells steps =
    if cells <> [] && steps < up_to then spread (List.concat_map next_to cells) (steps + 1)
  in
  spread (reach start) 0;
  (!count, fun pos -> is_near.(index pos))
;;

(* Nobody is ever locked in, nor cut off from a staircase. *)
let test_ways () =
  let things = ref 0
  and shelves = ref 0
  and doorways = ref 0
  and corridors = ref 0
  and loops = ref 0 in
  for _ = 1 to 1500 do
    let config = random_config () in
    let level = Building.generate ~rng (rules config) in
    let all tile = Level.find_all level tile in
    let count tile = Iarray.length (all tile) in
    let can_climb = config.staircases_per_floor > 0 in
    check "exits" (count Exit = 4);
    check "exits are downstairs" (Iarray.for_all (fun (p : Level.pos) -> p.z = 0) (all Exit));
    let most = Rules.generators (rules config) in
    let light = Level.distances level (Iarray.to_list (all Exit)) ~up_to:Rules.daylight in
    let is_lit { Level.x; y; z } = z = 0 && Level.distance level light ~x ~y ~z < Level.far in
    check "shelves" (count Shelf <= Rules.shelves (rules config) * level.floors);
    shelves := !shelves + count Shelf;
    check "of use" (not (Iarray.exists is_lit (all Shelf)));
    check "generators" (count Generator <= most && count Generator >= 2);
    for z = 0 to level.floors - 1 do
      let is_here (p : Level.pos) = p.z = z in
      if can_climb && z > 0
      then
        check "every floor can be reached" (Iarray.exists is_here (all Stairs_down));
      if not can_climb && z > 0
      then
        check "no generator out of reach" (not (Iarray.exists is_here (all Generator)));
      let cells = List.filter (fun (pos : Level.pos) -> pos.z = z) (positions level) in
      let is_empty pos =
        match Level.tile level pos with
        | Empty | Shelf -> true
        | _ -> false
      in
      let empty = List.filter is_empty cells in
      let connected, _ = near level (List.hd empty) in
      check "a floor is in one piece" (connected = List.length empty);
      List.iter
        (fun ({ Level.x; y; _ } as pos) ->
          let left = { pos with x = x - 1 }
          and right = { pos with x = x + 1 }
          and above = { pos with y = y - 1 }
          and below = { pos with y = y + 1 } in
          (* Between any two open sides, without leaving the 8 cells around. *)
          let check_around () =
            let corner x y = if is_empty { pos with x; y } then 1 else 0 in
            let ring =
              [ (above, corner (x + 1) (y - 1)); (right, corner (x + 1) (y + 1));
                (below, corner (x - 1) (y + 1)); (left, corner (x - 1) (y - 1)) ]
            in
            let side i = is_empty (fst (List.nth ring (i land 3)))
            and next i = snd (List.nth ring (i land 3)) = 1 in
            for i = 0 to 3 do
              if side i && side (i + 1) then check "around a corner of stairs" (next i);
              if side i && side (i + 2)
              then (
                incr corridors;
                check "around stairs"
                  ((next i && side (i + 1) && next (i + 1))
                   || (next (i + 2) && side (i + 3) && next (i + 3))))
            done
          in
          match Level.tile level pos with
          | (Stairs_up | Stairs_down | Generator | Exit) as tile ->
            if List.mem tile [ Stairs_up; Stairs_down ] then check_around ();
            incr things;
            check "things can be used" (List.exists is_empty [ left; right; above; below ])
          | Shelf ->
            let is_open pos = Level.walkable (Level.tile level pos) in
            (match List.map is_open [ left; right; above; below ] with
             | [ true; true; false; false ] | [ false; false; true; true ] -> incr doorways
             | sides -> check "shelves are on the way" (List.mem true sides));
            check
              "nothing else is there"
              (List.for_all
                 (fun pos -> List.mem (Level.tile level pos) [ Empty; Wall; Glass; Outside ])
                 [ left; right; above; below ])
          | Wall | Glass ->
            let check_way a b =
              if is_empty a && is_empty b
              then (
                incr loops;
                check "a way around walls" (snd (near level a ~up_to:14) b))
            in
            check_way left right;
            check_way above below
          | _ -> ())
        cells
    done
  done;
  check "ways were varied" (!things > 5000 && !loops > 5000 && !corridors > 1000);
  check
    (Printf.sprintf "%d of %d shelves in doorways" !doorways !shelves)
    (!shelves > 3000 && 2 * !doorways > !shelves)
;;

let test_levels () =
  for _ = 1 to 2000 do
    let config = random_config () in
    let level = Building.generate ~rng (rules config) in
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
          check "stairs lead to those that go back"
            (Level.tile level arrival <> Level.tile level pos && Level.follow_stairs level arrival = pos)
        | Empty | Shelf | Wall | Glass | Generator | Exit | Outside ->
          check "no stairs, no move" (Level.follow_stairs level pos = pos))
      (positions level)
  done
;;

(* Cells are found where they were put, and nowhere else. *)
let test_get () =
  let tiles = [| Level.Empty; Wall; Glass; Stairs_up; Stairs_down; Generator; Shelf; Exit |] in
  for _ = 1 to 200 do
    let width = 1 + int 5
    and height = 1 + int 5
    and floors = 1 + int 3 in
    let tile_at { Level.x; y; z } = tiles.((x + (2 * y) + (3 * z)) mod 7) in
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

(* The ground seen, written the obvious way: no wall is across the line between the middles
   of the two cells. Being in the way is to cross the square of a wall, or to pass between
   two that touch. *)
let naive_ground (level : Level.t) ~(from : Level.pos) ~radius ~is_opaque =
  let opaque ~dx ~dy =
    is_opaque (Level.get level ~x:(from.x + dx) ~y:(from.y + dy) ~z:from.z)
  in
  let epsilon = 1e-9 in
  let is_hidden ~dx ~dy =
    let on_the_left = ref false
    and on_the_right = ref false
    and crossed = ref false in
    for x = min 0 dx to max 0 dx do
      for y = min 0 dy to max 0 dy do
        if opaque ~dx:x ~dy:y
        then (
          (* On which side of the line are the corners, in half cells. *)
          let sides =
            List.map
              (fun (i, j) -> (dx * ((2 * y) + j)) - (dy * ((2 * x) + i)))
              [ (-1, -1); (-1, 1); (1, -1); (1, 1) ]
          in
          let least = List.fold_left min max_int sides
          and most = List.fold_left max min_int sides in
          if least < 0 && most > 0 then crossed := true;
          if least = 0 then on_the_right := true;
          if most = 0 then on_the_left := true)
      done
    done;
    !crossed || (!on_the_left && !on_the_right)
  in
  List.concat_map
    (fun dx ->
      List.filter_map
        (fun dy ->
          let distance = Float.hypot (float dx) (float dy) in
          if distance <= (float (radius + 1) /. 2.) +. epsilon
             && (not (opaque ~dx ~dy))
             && not (is_hidden ~dx ~dy)
          then Some (from.x + dx, from.y + dy)
          else None)
        (List.init 21 (fun i -> i - 10)))
    (List.init 21 (fun i -> i - 10))
;;

let is_wall : Level.tile -> bool = function
  | Wall | Outside -> true
  | _ -> false
;;

let test_sight level ~(from : Level.pos) ~radius seen =
  let tile (x, y) = Level.get level ~x ~y ~z:from.z in
  let stands c = is_wall (tile c) || tile c = Glass in
  let ground = List.filter (fun c -> not (stands c)) seen in
  let all = Hashtbl.create 100 in
  List.iter (fun c -> Hashtbl.replace all c ()) seen;
  let is_seen = Hashtbl.mem all in
  let within a b = List.for_all (fun c -> List.mem c b) a in
  let least =
    naive_ground level ~from ~radius ~is_opaque:(fun tile -> is_wall tile || tile = Glass)
  and most = naive_ground level ~from ~radius ~is_opaque:is_wall in
  check "sees the ground" (within (List.filter (fun c -> tile c <> Glass) least) ground);
  check "not through walls" (within ground most);
  if Hashtbl.fold (fun c () sees_none -> sees_none && tile c <> Glass) all true
  then check "exactly" (List.sort compare ground = List.sort compare least);
  (* None floats in the dark. *)
  List.iter
    (fun ((x, y) as c) ->
      let is_ground (dx, dy) =
        let c = (x + dx, y + dy) in
        is_seen c && not (stands c)
      in
      let around = [ (-1, -1); (0, -1); (1, -1); (-1, 0); (1, 0); (-1, 1); (0, 1); (1, 1) ] in
      check "walls are around the ground" ((not (stands c)) || List.exists is_ground around))
    seen;
  (* Along a straight line of ground, and at its end. *)
  List.iter
    (fun (dx, dy) ->
      let rec follow n =
        let x = from.x + (n * dx)
        and y = from.y + (n * dy) in
        if n < 10 && is_seen (x, y) && not (stands (x, y))
        then (
          let around = [ (x + dx, y + dy); (x + dy, y + dx); (x - dy, y - dx) ] in
          check
            "walls have no holes"
            (List.for_all (fun c -> is_seen c || not (stands c)) around);
          follow (n + 1))
      in
      follow 0)
    [ (0, 1); (0, -1); (1, 0); (-1, 0) ]
;;

let test_windows () =
  let see tile =
    let level =
      Level.init ~width:12 ~height:8 ~floors:1 (fun { x; y; _ } ->
        if y > 0 then Wall else if x = 2 then tile else Empty)
    in
    let viewer = { Game.id = 1; role = Human; pos = { x = 0; y = 0; z = 0 } } in
    let rules = rules { default with width = 12; height = 8; human_view_radius = 10 } in
    let view = Game.view (Game.make_unsafe rules level [ viewer ]) (Game.canvas ()) 1 in
    let furthest = ref 0 in
    View.iter (Option.get view) ~f:(fun ~x ~y:_ tile ->
      if tile = Floor then furthest := max !furthest x);
    !furthest
  in
  check "through nothing, a window and a wall" (List.map see [ Empty; Glass; Wall ] = [ 5; 4; 1 ])
;;

let test_views () =
  for _ = 1 to 500 do
    let config = random_config () in
    let rules = rules config in
    let level = Building.generate ~rng rules in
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
        let cells = ref []
        and people = ref [] in
        View.iter view ~f:(fun ~x ~y tile ->
          let cell = ((x + pos.x, y + pos.y), tile) in
          match tile with
          | Human | Zombie -> people := cell :: !people
          | _ ->
            check "people come last" (!people = []);
            cells := cell :: !cells);
        let me = (pos.x, pos.y) in
        check "not what is under them" (not (List.mem_assoc me !cells));
        let compare_cells (a, _) (b, _) = compare a b in
        let positions = me :: List.map fst !cells |> List.sort compare in
        check "each visible cell once" (positions = List.sort_uniq compare positions);
        test_sight level ~from:pos ~radius positions;
        check "floor" (View.floor view = pos.z);
        check
          "what is under them"
          ((View.status view).under
           =
           match Level.tile level pos with
           | Shelf -> Shelf
           | Stairs_up -> Stairs_up
           | Stairs_down -> Stairs_down
           | _ -> Floor);
        check "view survives sending" (View.(of_string (to_string view)) = Some view);
        let has role' (x, y) =
          List.exists
            (fun (p : Game.player) -> p.role = role' && p.pos = { x; y; z = pos.z })
            players
        in
        List.iter
          (fun ((x, y), tile) ->
            let expected : View.tile =
              match Level.get level ~x ~y ~z:pos.z with
              | Empty -> Floor
              | Wall | Outside -> Wall
              | Glass -> Glass
              | Stairs_up -> Stairs_up
              | Stairs_down -> Stairs_down
              | Exit -> Exit_closed
              | Shelf -> Shelf
              | Generator ->
                let generators = Iarray.to_list game.generators in
                let is_here (g : Game.generator) = g.place = { x; y; z = pos.z } in
                Generator { lamps = Repair.lamps (List.find is_here generators).repair }
            in
            check "tile shown, even under someone" (tile = expected))
          !cells;
        (* Whoever is on a visible cell, whoever else is in front. *)
        let expected =
          List.filter_map
            (fun cell ->
              if cell = me
              then Some (cell, match role with Human -> View.Human | Zombie -> Zombie)
              else if has Zombie cell
              then Some (cell, Zombie)
              else if has Human cell
              then Some (cell, Human)
              else None)
            positions
        in
        check "people shown" (List.sort compare_cells !people = expected))
      players;
    check "no view for strangers" (Game.view game canvas 99 = None)
  done
;;

(* The largest allowed settings must fit in a view. *)
let test_largest_view () =
  let rules =
    rules
      { open_field with
        width = 100;
        height = 500;
        number_of_floor = 1;
        human_view_radius = 200
      }
  in
  let level = Level.empty rules in
  let viewer = { Game.id = 1; role = Human; pos = { x = 50; y = 250; z = 0 } } in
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
  and swapped = ref 0
  and infected = ref 0 in
  for _ = 1 to 2000 do
    let config =
      { (random_config ()) with
        width = 8 + int 2;
        height = 8 + int 2;
        max_player_count = 1
      }
    in
    let rules = rules config in
    let level = Building.generate ~rng rules in
    let walkable =
      List.filter (fun pos -> Level.walkable (Level.tile level pos)) (positions level)
      |> Array.of_list
    in
    (* Close to each other, so that they meet. *)
    let middle = walkable.(int (Array.length walkable)) in
    let distance (pos : Level.pos) =
      abs (pos.x - middle.x) + abs (pos.y - middle.y) + abs (pos.z - middle.z)
    in
    Array.sort (fun a b -> Int.compare (distance a) (distance b)) walkable;
    let walkable = Array.sub walkable 0 (Int.min 16 (Array.length walkable)) in
    let players =
      List.init 5 (fun id ->
        let role : Game.role = if int 3 = 0 then Zombie else Human in
        { Game.id; role; pos = walkable.(int (Array.length walkable)) })
    in
    let choices = [| None; Some `Up; Some `Down; Some `Left; Some `Right |] in
    let moves = Array.init 5 (fun _ -> choices.(int 5)) in
    (* Where they step, before any staircase takes them. *)
    let target (p : Game.player) =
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
      | Wall | Glass | Generator | Exit | Outside -> p.pos
      | Empty | Shelf | Stairs_up | Stairs_down -> { x; y; z }
    in
    let arrive p =
      let pos : Level.pos = target p in
      match Level.tile level pos with
      | _ when pos = p.pos -> pos
      | Stairs_up -> { pos with z = pos.z + 1 }
      | Stairs_down -> { pos with z = pos.z - 1 }
      | _ -> pos
    in
    let game = Game.make_unsafe rules level players in
    let after = (Game.step game ~moves:(fun id -> moves.(id)) ~elapsed:0.).players in
    List.iter2
      (fun (p : Game.player) (p' : Game.player) ->
        let pos = arrive p in
        let crossed (q : Game.player) =
          let far = abs (p.pos.x - q.pos.x) + abs (p.pos.y - q.pos.y) in
          p.pos.z = q.pos.z && far = 1 && target p = q.pos && target q = p.pos
        in
        let bitten =
          List.exists
            (fun (q : Game.player) ->
              let meets cell = List.mem cell [ target q; arrive q ] in
              q.role = Zombie && (meets pos || meets (target p) || crossed q))
            players
        in
        if List.exists (fun (q : Game.player) -> q.role = Zombie && crossed q) players
        then incr swapped;
        check "where a step leads" (p'.id = p.id && p'.pos = pos);
        check "who a step infects" (p'.role = if bitten then Zombie else p.role);
        if pos <> p.pos then incr moved;
        if pos.z <> p.pos.z then incr climbed;
        if p.role <> p'.role then incr infected)
      players
      after
  done;
  check
    "steps were varied"
    (!moved > 2000 && !climbed > 80 && !infected > 200 && !swapped > 20)
;;

(* Generated levels contain what was asked for, everywhere, and starts are fair. *)
let test_variety () =
  let config = { default with window_probability = 1. } in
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
  (* The last few cells take long to come by. *)
  check
    "starts anywhere"
    (Array.fold_left (fun count found -> if found then count + 1 else count) 0 starts > 390);
  check "anyone can be the zombie" (abs (zombies.(0) - 1000) < 150)
;;

let player id (role : Game.role) x y = { Game.id; role; pos = { x; y; z = 0 } }

let find (game : Game.t) id =
  List.find_opt (fun (p : Game.player) -> p.id = id) game.players
;;

let role game id = (Option.get (find game id)).role
let step ?(elapsed = 0.) game moves =
  Game.step game ~moves:(fun id -> List.assoc_opt id moves) ~elapsed
;;

let test_game () =
  let rules = rules { open_field with time_limit = 10 } in
  let level = Level.empty rules in
  let game = Game.make_unsafe rules level [ player 1 Zombie 0 0; player 2 Human 1 0 ] in
  check "not over yet" (not (Game.is_over (step game [] ~elapsed:9.9)));
  let late = step game [] ~elapsed:10. in
  check "over in time" (Game.is_over late);
  check "zombies don't infect neighbours" (role late 2 = Human);
  let points fate catches =
    Game.points { fate; escaped = 9; infected = 9; left_behind = 9; first_zombies = 9; catches }
  in
  check "two points to escape" (points Escaped 0 = 2);
  check "one for each catch" (points Infected 3 = 3 && points First_zombie 4 = 4);
  check "none for the others" (points Left_behind 0 = 0);
  let result ?(catches = 0) ?(first_zombies = 1) fate escaped infected left_behind =
    { Game.fate; escaped; infected; left_behind; first_zombies; catches }
  in
  check "too late" (Game.result late 2 = result Left_behind 0 0 1);
  let moved = step game [ (1, `Right) ] in
  check "zombies infect humans they reach" (role moved 2 = Zombie);
  let swapped = step game [ (1, `Right); (2, `Left) ] in
  check "swapping places infects" (role swapped 2 = Zombie);
  check "and counts" (Game.result swapped 1 = result First_zombie 0 1 0 ~catches:1);
  let followed = step game [ (1, `Right); (2, `Right) ] in
  check "following doesn't" (role followed 2 = Human);
  check "over when nobody is left to catch" (Game.is_over moved);
  check "caught" (Game.result moved 2 = result Infected 0 1 0);
  check "the first zombie" (Game.result moved 1 = result First_zombie 0 1 0 ~catches:1);
  check "a game is immutable" (role game 2 = Human);
  let alone = Game.remove_player game 1 in
  check "over if no zombie is left" (Game.is_over alone);
  check "free" (Game.result alone 2 = result Escaped 1 0 0 ~first_zombies:0);
  let against_edge = step game [ (1, `Up); (2, `Up) ] in
  check "the map has an edge" (against_edge.players = game.players);
  let started = Game.start ~rng rules [ 5; 6; 7 ] in
  let zombies = List.filter (fun (p : Game.player) -> p.role = Zombie) in
  check "one zombie to start with" (List.length (zombies started.players) = 1);
  let practice = Game.start ~rng rules [ 5 ] in
  check "nobody to fear alone" (role practice 5 = Human && not (Game.is_over practice))
;;

(* From the start to the way out, by hand. *)
(* How many steps it takes from each cell to one of the goals, trying every move. *)
let find_steps_to level goals =
  let come_from = Hashtbl.create 200 in
  let add_moves (pos : Level.pos) =
    List.iter
      (fun (dx, dy) ->
        let next = { pos with x = pos.x + dx; y = pos.y + dy } in
        let z =
          match Level.tile level next with
          | Stairs_up -> pos.z + 1
          | Stairs_down -> pos.z - 1
          | _ -> pos.z
        in
        Hashtbl.add come_from { next with z } pos)
      [ (0, -1); (0, 1); (-1, 0); (1, 0) ]
  in
  List.iter
    (fun (pos : Level.pos) ->
      if List.mem (Level.tile level pos) [ Empty; Shelf; Stairs_up; Stairs_down ] then add_moves pos)
    (positions level);
  let steps = Hashtbl.create 200 in
  let rec spread count = function
    | [] -> ()
    | places ->
      let places =
        List.filter (fun pos -> not (Hashtbl.mem steps pos)) (List.sort_uniq compare places)
      in
      List.iter (fun pos -> Hashtbl.add steps pos count) places;
      spread (count + 1) (List.concat_map (Hashtbl.find_all come_from) places)
  in
  spread 0 goals;
  steps
;;

(* The same are often asked for. *)
let steps_to =
  let last_level = ref None
  and known = Hashtbl.create 16 in
  fun level goals ->
    if not (Option.fold !last_level ~none:false ~some:(( == ) level))
    then (
      Hashtbl.reset known;
      last_level := Some level);
    match Hashtbl.find_opt known goals with
    | Some steps -> steps
    | None ->
      let steps = find_steps_to level goals in
      Hashtbl.add known goals steps;
      steps
;;

(* With a generator that was just repaired, and that all zombies hear for 300 ticks. Nobody can
   be next to it. *)
let make_noise config level players =
  let rules = rules { config with tick_delta = 0.01; repair = `Wires } in
  let place = Iarray.get (Level.find_all level Generator) 0 in
  let helpers =
    List.map (Level.next_to place) [ `Up; `Down; `Left; `Right ]
    |> List.filter (fun pos -> List.mem (Level.tile level pos) [ Level.Empty; Shelf ])
    |> List.mapi (fun i pos -> { Game.id = 100_000 + i; role = Human; pos })
  in
  let game = Game.make_unsafe rules level (players @ helpers)
  and canvas = Game.canvas () in
  let solve id =
    match (View.status (Option.get (Game.view game canvas id))).task with
    | Panel panel -> Some (Repairer.solved panel)
    | No_task | Breaker _ -> None
  in
  let solved = List.map (fun (p : Game.player) -> (p.id, solve p.id)) helpers in
  let after =
    Game.step game
      ~moves:(fun _ -> None)
      ~panels:(fun id -> Option.join (List.assoc_opt id solved))
      ~elapsed:0.
  in
  check "repaired by all" (after.still_needed = game.still_needed - 1);
  let leave game (p : Game.player) = Game.remove_player game p.id in
  (List.fold_left leave after helpers, place)
;;

(* The noise must be towards some cell that is on one of the shortest ways, and that can be
   seen. *)
let check_noise level (from : Level.pos) goals noise =
  let steps = steps_to level goals in
  match (noise : (View.way * int * int) option) with
  | None ->
    let known = Hashtbl.find_opt steps from in
    check "no noise" (known = None || known = Some 0);
    false
  | Some (way, dx, dy) ->
    check "a noise for something" (Hashtbl.mem steps from);
    let all = Hashtbl.find steps from in
    (* All the shortest ways, until they leave the floor. *)
    let reached = Hashtbl.create 50 in
    let ways = ref [] in
    let rec follow (pos : Level.pos) =
      if not (Hashtbl.mem reached pos)
      then (
        Hashtbl.add reached pos ();
        if Hashtbl.find steps pos = 0 then ways := View.Straight :: !ways;
        List.iter
          (fun (dx, dy) ->
            let next = { pos with x = pos.x + dx; y = pos.y + dy } in
            let is_next pos' = Hashtbl.find_opt steps pos' = Some (Hashtbl.find steps pos - 1) in
            match Level.tile level next with
            | Stairs_up when is_next { next with z = pos.z + 1 } ->
              Hashtbl.replace reached next ();
              ways := By_stairs_up :: !ways
            | Stairs_down when is_next { next with z = pos.z - 1 } ->
              Hashtbl.replace reached next ();
              ways := By_stairs_down :: !ways
            | Stairs_up | Stairs_down -> ()
            | _ -> if is_next next then follow next)
          [ (0, -1); (0, 1); (-1, 0); (1, 0) ])
    in
    if all > 0 then follow from;
    check "by the right way" (List.mem way !ways);
    let is_in_line (pos : Level.pos) =
      let x = float (pos.x - from.x)
      and y = float (pos.y - from.y) in
      let angle = Float.atan2 y x -. Float.atan2 (float dy) (float dx) in
      pos <> from
      && Float.cos angle > 0.89
      (* Points of the line, away from its ends. *)
      && List.for_all
           (fun i ->
             let along start d = Float.to_int (Float.round (float start +. (d *. float i /. 40.))) in
             let cell = { from with x = along from.x x; y = along from.y y } in
             (* Along a border, either side can do. *)
             let is_on_border =
               let near v = Float.abs (Float.abs (v -. Float.trunc v) -. 0.5) < 0.03 in
               near (x *. float i /. 40.) || near (y *. float i /. 40.)
             in
             cell = pos || cell = from || is_on_border
             || List.mem (Level.tile level cell) [ Empty; Shelf ])
           (List.init 39 succ)
    in
    check
      "towards a cell of the way"
      (Hashtbl.fold (fun pos () found -> found || is_in_line pos) reached false);
    true
;;

(* All generators that there can be. *)
let test_sides () =
  for i = 0 to Sides.count - 1 do
    let lamps = Option.get (Sides.of_int i) in
    check "a number" (Sides.to_int lamps = i);
    let sides = Sides.with_lamps lamps in
    let is_lit side = Sides.get lamps side = Lit in
    check "works" (Sides.works lamps = (sides <> [] && List.for_all is_lit sides));
    let solution = Sides.solution lamps in
    let flip_all = List.fold_left Sides.flip lamps in
    check "it can be repaired" (sides = [] || Sides.works (flip_all solution));
    check "in any order" (flip_all (List.rev solution) = flip_all solution);
    check "nothing to do" (Sides.works lamps = (solution = [] && sides <> []));
    List.iter
      (fun side ->
        let after = Sides.flip lamps side in
        check "the same sides" (Sides.with_lamps after = sides);
        check "both ways" (Sides.flip after side = lamps);
        check "one's own" (List.mem side sides = List.mem side (Sides.flipped_by lamps side));
        List.iter
          (fun other ->
            let is_changed = Sides.get lamps other <> Sides.get after other in
            check "those that it says" (is_changed = List.mem other (Sides.flipped_by lamps side)))
          Sides.all;
        let left = List.length (Sides.solution after) - List.length solution in
        check "closer or further"
          (left = if not (List.mem side sides) then 0 else if List.mem side solution then -1 else 1))
      Sides.all;
    if sides <> []
    then (
      let scrambled = Sides.scramble rng sides in
      check "something to do"
        (Sides.with_lamps scrambled = sides
         && List.length (Sides.solution scrambled)
            >= (match List.length sides with 4 -> 3 | n -> min 2 n)))
  done
;;

(* What all puzzles have to be. *)
let test_panels () =
  let kinds = ref [] in
  let is_solved_without i panel solution =
    Panel.is_solved (List.fold_left Panel.press panel (List.filter (( <> ) i) solution))
  in
  List.iter
    (fun kind ->
      check "explained" (Panel.how kind <> "");
      for _ = 1 to 1000 do
        let panel = Panel.make rng kind in
        check "a number" (Panel.of_int (Panel.to_int panel) = Some panel);
        check "sent" (Protocol.(decode_command (encode_command (Panel panel))) = Some (Panel panel));
        check "a task" (Repair.(decode_task (encode_task (Panel panel))) = Some (Panel panel));
        check "a title that fits" (String.length (Panel.title panel) <= 20);
        check "not solved" (not (Panel.is_solved panel));
        let solution = Panel.solution panel in
        check "some work, never too much" (List.length solution >= 10 && List.length solution <= 14);
        check "nothing to spare" (not (List.exists (fun i -> is_solved_without i panel solution) solution));
        kinds := panel :: List.filter (fun other -> not (Panel.is_same other panel)) !kinds;
        let another = Panel.another rng panel in
        check "another one" (not (Panel.is_same panel another || Panel.is_solved another));
        let steps = List.fold_left (fun all i -> Panel.press (List.hd all) i :: all) [ panel ] solution in
        check "it can be solved" (Panel.is_solved (List.hd steps));
        check "and not before" (not (List.exists Panel.is_solved (List.tl steps)));
        check "in any order" (List.fold_left Panel.press panel (List.rev solution) = List.hd steps);
        check "the same panel" (List.for_all (Panel.is_same panel) steps);
        let cells = List.init Puzzle.cells in
        for i = 0 to Puzzle.cells - 1 do
          check "a press is seen" (cells (Panel.cell panel) <> cells (Panel.cell (Panel.press panel i)))
        done
      done)
    [ `Wires ];
  check (Printf.sprintf "varied: %d" (List.length !kinds)) (List.length !kinds > 100);
  check "no such panel" (Panel.of_int (-1) = None && Panel.of_int Panel.count = None);
  (* The current goes everywhere, from the left. *)
  let panel = Repairer.solved (Panel.make rng `Wires) in
  let lit panel = List.filter (fun i -> (Panel.cell panel i).is_lit) (List.init Puzzle.cells Fun.id) in
  check "everywhere" (List.length (lit panel) = Puzzle.cells);
  let turned = List.init 4 (fun n -> List.fold_left Panel.press panel (List.init n (fun _ -> 3))) in
  check "from the left" (List.exists (fun panel -> lit panel = []) turned)
;;

(* Someone in front of a panel. *)
let test_board () =
  let open Board in
  List.iter
    (fun kind ->
      for _ = 1 to 200 do
        let panel = Panel.make rng kind in
        let play t commands ~now =
          List.fold_left
            (fun (t, sent) command ->
              let t, command = obey t command ~now in
              (t, sent @ Option.to_list command))
            (t, [])
            commands
        in
        let all = [ Protocol.Move `Up; Act; Quit; Ready ] in
        check "there is no panel" (play none all ~now:0. = (none, all));
        let there = next none (Some panel) ~now:10. in
        check "closed" ((not (is_open there)) && look there ~now:10. = None);
        let others = [ Protocol.Move `Up; Quit; Ready ] in
        check "it is only there" (play there others ~now:10. = (there, others));
        let inside, sent = play there [ Act ] ~now:10. in
        check "open" (is_open inside && sent = []);
        check "in the middle" (look inside ~now:10. = Some { panel; cursor = Some 4 });
        check "nothing to undo" (hold inside ~since:10. ~now:10.45 = (inside, None));
        let steered, sent = play inside [ Move `Up; Move `Up; Move `Right; Act ] ~now:11. in
        let pressed = Panel.press panel 2 in
        check "steered" (look steered ~now:11. = Some { panel = pressed; cursor = Some 2 });
        check "only the press is sent" (sent = [ Protocol.Panel pressed ]);
        check "the server is late" (look (next steered (Some panel) ~now:11.4) ~now:11.4 = look steered ~now:11.);
        let late = next steered (Some panel) ~now:13. in
        check "it was changed" (look late ~now:13. = Some { panel; cursor = Some 2 });
        (* Out, with a key that is held from now on. *)
        let out, sent = play steered [ Act ] ~now:12. in
        check "pressed" (sent = [ Protocol.Panel (Panel.press pressed 2) ]);
        let out, sent = hold out ~since:12. ~now:12.45 in
        check "that press is undone" (sent = Some (Panel pressed) && not (is_open out));
        let out, _ = play out [ Act ] ~now:12.6 in
        check "as it was" (look out ~now:12.6 = Some { panel = pressed; cursor = Some 4 });
        let out, sent = play steered [ Quit; Quit ] ~now:12. in
        check "one is for the panel" ((not (is_open out)) && sent = [ Protocol.Quit ]);
        (* With fingers. *)
        check "not from outside" (press there 3 ~now:12. = None);
        check "nothing there" (press inside 9 ~now:12. = None && press inside (-1) ~now:12. = None);
        let solved =
          List.fold_left (fun t i -> fst (Option.get (press t i ~now:20.))) inside (Panel.solution panel)
        in
        check "solved" (not (is_open solved));
        let shown = Some { panel = Repairer.solved panel; cursor = None } in
        let gone = next solved None ~now:20.5 in
        check "for a moment" (look gone ~now:20.5 = shown && look gone ~now:21. = None);
        check "no more" (press solved 1 ~now:20. = None && snd (play solved [ Act ] ~now:20.) = []);
        check "they can walk" (snd (play solved [ Move `Up ] ~now:20.) = [ Move `Up ]);
        check "away" (next steered None ~now:12. = none)
      done)
    [ `Wires ]
;;

(* The space bar in a terminal, by when it comes. *)
let test_repeats () =
  let hear times =
    List.fold_left
      (fun (t, heard) now ->
        let t, what = Repeats.press t ~now in
        (t, heard @ [ what ]))
      (Repeats.none, [])
      times
    |> snd
  in
  let held ~from ~delay ~every = from :: List.init 30 (fun i -> from +. delay +. (float i *. every)) in
  check "taps" (List.for_all (( = ) `Pressed) (hear [ 0.; 0.15; 0.3; 1.; 5. ]));
  List.iter
    (fun (delay, every) ->
      let heard = hear (0.5 :: 1. :: held ~from:2. ~delay ~every) in
      check "held, once" (List.filteri (fun i _ -> i < 6) heard = [ `Pressed; `Pressed; `Pressed; `Pressed; `Repeated; `Held 2. ]);
      check "then nothing" (List.for_all (( = ) `Repeated) (List.filteri (fun i _ -> i >= 6) heard)))
    [ (0.25, 0.03); (0.4, 0.09); (0.66, 0.04) ]
;;

(* Around a generator, in the middle of nowhere. *)
let test_breakers () =
  let level =
    Level.init ~width:40 ~height:8 ~floors:1 (fun { x; y; _ } ->
      match (x, y) with
      | 5, 3 | 20, 7 -> Generator
      | 5, 5 -> Shelf
      | _ -> Empty)
  in
  let canvas = Game.canvas () in
  let sides_of = [ (1, Sides.Up, (5, 2)); (2, Right, (6, 3)); (3, Down, (5, 4)); (4, Left, (4, 3)) ] in
  let lamps (game : Game.t) = Repair.lamps (Iarray.get game.generators 0).repair in
  let step ?(acts = []) ?(moves = []) game =
    Game.step
      game
      ~moves:(fun id -> List.assoc_opt id moves)
      ~acts:(fun id -> List.mem id acts)
      ~elapsed:0.
  in
  let status game id = View.status (Option.get (Game.view game canvas id)) in
  let hears game = Option.is_some (status game 9).noise in
  let rec wait n game = if n = 0 then game else wait (n - 1) (step game) in
  let rules =
    rules { open_field with width = 40; height = 8; tick_delta = 0.5; repair = `Breakers }
  in
  for seed = 0 to 100 do
    let game =
      Game.make_unsafe
        ~seed
        rules
        level
        (player 9 Zombie 39 0
         :: player 5 Human 4 2
         :: List.map (fun (id, _, (x, y)) -> player id Human x y) sides_of)
    in
    check "breakers"
      (List.for_all (fun (id, _, _) -> (status game id).task = Breaker Idle) sides_of);
    check "not from the corner, nor for zombies" ((status game 5).task = No_task && (status game 9).task = No_task);
    check "nothing by itself" (lamps (wait 5 game) = lamps game && not (hears (wait 5 game)));
    let solution = Sides.solution (lamps game) in
    List.iter
      (fun (id, side, _) ->
        (* Two seconds are four ticks. *)
        let pull ?(acts = [ id; 5 ]) () = wait 3 (step game ~acts) in
        let after = pull () in
        check "its own" (lamps after = Sides.flip (lamps game) side);
        let started = step game ~acts:[ id ] in
        let pulled n = (status (wait n started) id).task in
        check "little by little"
          (List.map pulled [ 0; 1; 2; 3 ]
           = View.[ Breaker (Mine 50); Breaker (Mine 75); Breaker (Mine 100); Breaker Idle ]);
        check "not before" (lamps (wait 2 started) = lamps game);
        check "only once" (lamps (wait 9 started) = lamps after);
        let is_right = List.mem side solution in
        check "heard all along" (List.for_all (fun n -> hears (wait n started)) [ 0; 1; 2; 3 ]);
        check "for two seconds more if wrong"
          (List.for_all (fun n -> hears (wait n after) = not is_right) [ 1; 2; 3 ]
           && not (hears (wait 4 after)));
        check "not the shelf" ((Iarray.get after.shelves 0).state = Standing);
        (* It is pulled from where they were. *)
        let gone = step (wait 2 started) ~moves:[ (id, `Up); (id, `Left) ] in
        check "on the way" (lamps gone = lamps after);
        check "it springs back" (lamps (wait 9 (Game.remove_player started id)) = lamps game);
        let out, back =
          match side with
          | Up -> (`Up, `Down)
          | Down -> (`Down, `Up)
          | Left -> (`Left, `Right)
          | Right -> (`Right, `Left)
        in
        let away = step (wait 1 started) ~moves:[ (id, out) ] in
        (* Who only stands there doesn't pull it, and is told so. *)
        let stands (p : Game.player) = if p.id = 5 then { p with pos = (Option.get (find game id)).pos } else p in
        let two = Game.make_unsafe ~seed rules level (List.map stands game.players) in
        let theirs = step two ~acts:[ id ] in
        check "whose it is"
          ((status theirs id).task = Breaker (Mine 50) && (status theirs 5).task = Breaker (Theirs 50));
        check "not theirs" (lamps (wait 9 (Game.remove_player theirs id)) = lamps two);
        let helped = step theirs ~acts:[ 5 ] in
        check "a hand" ((status helped 5).task = Breaker (Mine 75));
        check "goes on without them"
          (lamps (wait 9 (Game.remove_player helped id)) = Sides.flip (lamps two) side);
        check "quiet once let go" (hears started && not (hears (step away)));
        let back = step away ~moves:[ (id, back) ] in
        check "all the way"
          (lamps (wait 9 back) = lamps game && (status back id).task = Breaker Idle);
        let mashed = List.fold_left (fun game () -> step game ~acts:[ id ]) game [ (); (); (); () ] in
        check "no faster" (lamps mashed = lamps after))
      sides_of;
    let ids = List.filter_map (fun (id, side, _) -> if List.mem side solution then Some id else None) sides_of in
    let together = wait 3 (step game ~acts:ids) in
    check "together" (Sides.works (lamps together) && together.still_needed = 1 && hears together);
    let repaired = List.fold_left (fun game id -> wait 3 (step game ~acts:[ id ])) game ids in
    check "one by one" (Sides.works (lamps repaired) && repaired.still_needed = 1);
    check "loud for three seconds" (hears (wait 5 repaired) && not (hears (wait 6 repaired)));
    check "done" ((status repaired 1).task = No_task);
    let after = step repaired ~acts:[ 1; 3 ] in
    check "it stays so" (lamps (wait 9 after) = lamps repaired);
    check "then the shelf" ((Iarray.get after.shelves 0).state <> Standing)
  done
;;

(* Around the same generator, with panels. *)
let test_half_done () =
  let level =
    Level.init ~width:40 ~height:8 ~floors:1 (fun { x; y; _ } ->
      if (x, y) = (5, 3) || (x, y) = (20, 7) then Generator else Empty)
  in
  let canvas = Game.canvas () in
  let rules = rules { open_field with width = 40; height = 8; tick_delta = 0.5; repair = `Wires } in
  let step ?(panels = []) ?(moves = []) game =
    Game.step
      game
      ~moves:(fun id -> List.assoc_opt id moves)
      ~panels:(fun id -> List.assoc_opt id panels)
      ~elapsed:0.
  in
  let rec wait n game = if n = 0 then game else wait (n - 1) (step game) in
  let status game id = View.status (Option.get (Game.view game canvas id)) in
  let panel game id =
    match (status game id).task with
    | Panel panel -> panel
    | No_task | Breaker _ -> failwith "no panel"
  in
  let hears game = Option.is_some (status game 9).noise in
  let is_same a b = Panel.to_int a = Panel.to_int b in
  let ways = ref [] in
  for seed = 0 to 100 do
    (* Those of a pair of sides that has panels, and how to walk away. *)
    let start zombie =
      let players =
        [ player 1 Human 5 2; player 2 Human 6 3; player 3 Human 5 4; player 4 Human 4 3; zombie ]
      in
      Game.make_unsafe ~seed rules level players
    in
    let game = start (player 9 Zombie 39 0) in
    let is_there id = (status game id).task <> No_task in
    let one, other, out, back =
      if is_there 1 then (1, 3, `Up, `Down) else (2, 4, `Right, `Left)
    in
    ways := one :: !ways;
    check "opposite sides" (List.filter is_there [ 1; 2; 3; 4 ] = [ one; other ]);
    let dealt = panel game one in
    let i = int Puzzle.cells in
    let turned = Panel.press dealt i in
    let half = step game ~panels:[ (one, turned) ] in
    check "it stays while they are there" (is_same (panel (wait 9 half) one) turned && not (hears half));
    let come_back game = step (step game ~moves:[ (one, out) ]) ~moves:[ (one, back) ] in
    let left = step half ~moves:[ (one, out) ] in
    check "all hear it" (hears left && hears (wait 5 left) && not (hears (wait 6 left)));
    let again = panel (step left ~moves:[ (one, back) ]) one in
    check "another one" (not (is_same again turned || is_same again dealt || Panel.is_solved again));
    check "once" (is_same (panel (come_back (come_back half)) one) again);
    check "not the other side" (is_same (panel left other) (panel game other));
    (* They did both in the same tick. *)
    check "on the way out" (hears (step game ~panels:[ (one, turned) ] ~moves:[ (one, out) ]));
    let looked = step game ~moves:[ (one, out) ] in
    check "looking is free" (not (hears looked) && is_same (panel (come_back game) one) dealt);
    let undone = List.fold_left (fun game panel -> step game ~panels:[ (one, panel) ]) half
      [ Panel.press turned i; Panel.press (Panel.press turned i) i; dealt ] in
    check "so is undoing it" (not (hears (step undone ~moves:[ (one, out) ])));
    check "quitting is leaving" (hears (step (Game.remove_player half one)));
    (* Someone else is there: it goes on. *)
    let stands (p : Game.player) =
      if p.id = other then { p with pos = (Option.get (find game one)).pos } else p
    in
    let two = Game.make_unsafe ~seed rules level (List.map stands game.players) in
    let helped = step (step two ~panels:[ (one, turned) ]) ~moves:[ (one, out) ] in
    check "a hand" ((not (hears helped)) && is_same (panel helped other) turned);
    check "then both left" (hears (step helped ~moves:[ (other, out) ]));
    (* Caught in front of it. *)
    let pos = (Option.get (find game one)).pos in
    let zombie = { (player 9 Zombie 0 0) with pos = Level.next_to pos out } in
    let caught = step (step (start zombie) ~panels:[ (one, turned) ]) ~moves:[ (9, back) ] in
    check "caught" (role caught one = Zombie && hears caught);
    (* What is done is done. *)
    let solved = step game ~panels:[ (one, Repairer.solved dealt) ] in
    let gone = step solved ~moves:[ (one, out) ] in
    check "one side" ((not (hears gone)) && (status gone other).task <> No_task);
    let half = step gone ~panels:[ (other, Panel.press (panel gone other) i) ] in
    let half = step (Game.remove_player half other) in
    let lamps = Repair.lamps (Iarray.get half.generators 0).repair in
    let lit = List.filter (fun side -> Sides.get lamps side = Lit) Sides.all in
    check "its lamp stays" (hears half && List.length lit = 1);
    let both = step gone ~panels:[ (other, Repairer.solved (panel gone other)) ] in
    check "both sides" (both.still_needed = game.still_needed - 1 && hears both)
  done;
  check "not always the same sides" (List.mem 1 !ways && List.mem 2 !ways)
;;

(* Someone who does what the lesson says learns everything. *)
let test_lesson () =
  let learn ?(repair = `Wires) ~drops () =
    let practice = Practice.start_lesson repair in
    let seen = ref []
    and ticks = ref 0
    and before = ref None in
    let rec go () =
      match Practice.now practice with
      | Waiting _ -> failwith "nobody to wait for"
      | Game_over { result; _ } -> result.fate
      | Update view ->
        incr ticks;
        check "it has an end" (!ticks < 200);
        let step = Practice.lesson practice in
        if not (List.mem step !seen) then seen := step :: !seen;
        let scene = Scene.of_view ?before:!before view in
        let can_act = Option.is_some (News.action scene) in
        List.iter
          (fun (has_fingers, is_open) ->
            check "told" (Lesson.explain step ~repair ~has_fingers ~can_act ~is_open <> ""))
          [ (true, true); (true, false); (false, true); (false, false) ];
        before := Some scene;
        let explore () =
          Option.iter
            (fun move -> Practice.obey practice (Move move))
            (Explorer.next ~rng scene)
        in
        (match (step, Repairer.next view) with
         | Repair, Some (Go move) -> Practice.obey practice (Move move)
         | Repair, Some Pull -> Practice.obey practice Act
         | Repair, Some Stay -> ()
         | Repair, Some (Put panel) -> Practice.obey practice (Panel panel)
         | Repair, None -> failwith "nothing to repair"
         | Drop_shelf, _ when drops && News.action scene = Some Drop_shelf ->
           Practice.obey practice Act
         | Throw_flare, _ ->
           check "at once" (News.action scene = Some Throw_flare);
           Practice.obey practice Act
         | Wait_for_light, _ -> ()
         | (Walk | Go_to_generator | Drop_shelf | Go_down | Get_out), _ ->
           check "not before" (News.action scene <> Some Throw_flare);
           explore ());
        Practice.tick practice;
        go ()
    in
    let fate = go () in
    check "out" (fate = Escaped);
    (List.rev !seen, !ticks)
  in
  List.iter
    (fun repair ->
      let seen, ticks = learn ~repair ~drops:true () in
      check "all the steps, in order" (seen = Lesson.steps);
      check "tiny" (float ticks *. 0.5 < 30.))
    [ `Breakers; `Wires ];
  check "without the shelf" (fst (learn ~drops:false ()) = Lesson.steps);
  let lamps = Repair.lamps (Iarray.get (Lesson.game `Wires ()).generators 0).repair in
  check "panels where it says"
    (List.for_all
       (fun (side : Sides.side) ->
         (Sides.get lamps side = Dark) = (side = Up || side = Down))
       Sides.all)
;;

let test_escape () =
  let rules =
    rules { default with width = 12; height = 8; tick_delta = 1.; repair = `Wires }
  in
  let rows =
    [ "E..........."; "...........G"; "............"; "....G......."; "............";
      "...........G"; "............"; "............" ]
  in
  let level =
    Level.init ~width:12 ~height:8 ~floors:2 (fun { x; y; z } ->
      match (List.nth rows y).[x] with
      | 'E' when z = 0 -> Exit
      | 'G' when z = 0 -> Generator
      | _ when (x, y, z) = (9, 7, 0) -> Stairs_up
      | _ -> Empty)
  in
  let canvas = Game.canvas () in
  let status game id = View.status (Option.get (Game.view game canvas id)) in
  let tile game id ~x:tx ~y:ty =
    let { Level.x; y; _ } = (Option.get (find game id)).pos in
    let found = ref None in
    View.iter (Option.get (Game.view game canvas id)) ~f:(fun ~x:dx ~y:dy tile ->
      if (x + dx, y + dy) = (tx, ty) then found := Some tile);
    !found
  in
  let rec wait n game = if n = 0 then game else wait (n - 1) (step game []) in
  (* 1 is next to the first generator, and 3 is upstairs. *)
  let upstairs = { (player 3 Human 9 0) with pos = { x = 9; y = 0; z = 1 } } in
  let players = [ player 1 Human 3 3; player 2 Human 0 7; upstairs; player 4 Zombie 7 3 ] in
  let rec with_panel seed =
    let game = Game.make_unsafe ~seed rules level players in
    match (status game 1).task with
    | Panel wiring -> (game, wiring)
    | Breaker _ -> failwith "no breakers"
    | No_task -> with_panel (seed + 1)
  in
  let game, wiring = with_panel 0 in
  let lamps left right =
    let lamps = Sides.(set (set none Left left) Right right) in
    Some (View.Generator { lamps })
  in
  let wire ?(id = 1) wiring game =
    Game.step
      game
      ~moves:(fun _ -> None)
      ~panels:(fun i -> if i = id then Some wiring else None)
      ~elapsed:0.
  in
  check "two are needed" ((status game 1).needed = 2);
  check "dark" (tile game 1 ~x:4 ~y:3 = lamps Dark Dark);
  check "exits are closed" (tile game 1 ~x:0 ~y:0 = Some Exit_closed);
  check "not heard before" ((status game 4).noise = None);
  check "can't walk on it" ((step game [ (1, `Right) ]).players = game.players);
  let game = wait 4 game in
  check "nothing by itself" (tile game 1 ~x:4 ~y:3 = lamps Dark Dark);
  check "zombies hear it" ((status game 4).noise = Some (Straight, -1, 0));
  check "close" ((status game 1).danger = 2);
  check "not for zombies" ((status game 4).danger = 0);
  let left = step game [ (1, `Left) ] in
  check "no noise when left" ((status left 4).noise = None && (status left 1).task = No_task);
  let turned = Panel.press wiring 0 in
  let game = wire turned (wire ~id:2 (Panel.press wiring 8) game) in
  let left = step game [ (1, `Left) ] in
  check "but if it is half done" ((status left 4).noise <> None && (status left 1).task = No_task);
  let back = step (wait 5 left) [ (1, `Right) ] in
  let another =
    match (status back 1).task with
    | Panel another -> another
    | No_task | Breaker _ -> failwith "no panel"
  in
  check "it starts again" (another <> turned && not (Panel.is_solved another));
  let game = wire (Repairer.solved another) back in
  check "half" (tile game 1 ~x:4 ~y:3 = lamps Lit Dark && (status game 1).needed = 2);
  check "nothing more on this side" ((status game 1).task = No_task && (status game 4).noise = None);
  check "it stays solved" (tile (wire turned game) 1 ~x:4 ~y:3 = lamps Lit Dark);
  let around = List.fold_left (fun game move -> step game [ (1, move) ]) game in
  let game = around [ `Up; `Right; `Right; `Down ] in
  let other = match (status game 1).task with Panel other -> other | _ -> failwith "no panel" in
  let game = wire (Repairer.solved other) game in
  check "repaired" ((status game 1).needed = 1);
  check "all its lamps" (tile game 1 ~x:4 ~y:3 = lamps Lit Lit);
  check "loud" ((status game 4).noise = Some (Straight, -1, 0));
  check "humans find the next themselves" ((status game 1).noise = None);
  check "for the zombie too" ((status game 4).catches = 0);
  check "quiet after a while" ((status (wait 3 game) 4).noise = None);
  (* Someone in front of each panel of the last two. *)
  let all_repair ~players =
    let game = Game.make_unsafe rules level players in
    let game = wait 3 game in
    check "not yet" (game.still_needed = 2);
    let solve id =
      match Option.map (fun view -> (View.status view).task) (Game.view game canvas id) with
      | Some (Panel wiring) -> Some (Repairer.solved wiring)
      | _ -> None
    in
    let wires = List.map (fun (p : Game.player) -> (p.id, solve p.id)) players in
    let game =
      Game.step game ~moves:(fun _ -> None) ~panels:(fun id -> List.assoc id wires) ~elapsed:0.
    in
    check "both work" (game.still_needed = 0);
    game
  in
  let a = player 1 Human 11 0
  and b = player 2 Human 11 2
  and c = player 3 Human 11 4
  and d = player 5 Human 11 6 in
  let zombie = player 4 Zombie 1 0 in
  let near_exit = player 6 Human 0 2 in
  let upstairs' = { upstairs with id = 7 } in
  let game = all_repair ~players:[ a; b; c; d; zombie; near_exit; upstairs' ] in
  check "exits are open" ((status game 6).needed = 0);
  check "seen open" (tile game 6 ~x:0 ~y:0 = Some Exit_open);
  check "humans look for them" ((status game 1).noise = None);
  check "zombies hear the generators" ((status game 4).noise = Some (Straight, 1, 0));
  check "not for long" ((status (wait 3 game) 4).noise = None);
  check "daylight" (tile game 6 ~x:1 ~y:1 = Some Daylight);
  check "not far" (tile game 6 ~x:2 ~y:1 = Some Floor && tile game 6 ~x:0 ~y:3 = Some Floor);
  check "no fear in it" ((status game 6).danger = 0);
  let countdown game = (status game 6).countdown in
  check "how long it takes" (countdown game = 5 && countdown (wait 1 game) = 4);
  check "only humans get out" ((status game 4).countdown = 0);
  let still_there = find (step game [ (4, `Left) ]) 4 in
  let is_in (z : Game.player) = z.pos <> { x = 0; y = 0; z = 0 } in
  check "not for zombies" (Option.fold still_there ~none:false ~some:is_in);
  check "upstairs, by no staircase" ((status game 7).noise = None);
  let game = step game [ (6, `Up) ] in
  check "still in" (find game 6 <> None && game.escaped = []);
  let game = step game [ (6, `Up) ] in
  check "out" (find game 6 = None && game.escaped = [ 6 ]);
  (* 5 seconds in the light are enough, in all. *)
  let come_in = step (all_repair ~players:[ a; b; c; d; zombie; near_exit ]) [] in
  let twice = step (wait 2 come_in) [ (6, `Down) ] in
  check "back in the dark" ((status twice 6).under = Floor && (status twice 6).countdown = 0);
  let again = step (wait 3 twice) [ (6, `Up) ] in
  check "not yet" ((status again 6).under = Daylight && (status again 6).countdown = 1);
  let out = step again [] in
  check "out of the light" (find out 6 = None && out.escaped = [ 6 ]);
  (* In daylight, which goes from 0,2 to 2,0. *)
  let meet human zombie moves =
    let human = player 1 Human (fst human) (snd human)
    and zombie = player 4 Zombie (fst zombie) (snd zombie) in
    let game = all_repair ~players:[ human; zombie; { a with id = 8 }; b; c; d ] in
    step game moves
  in
  let place game id =
    let { Level.x; y; _ } = (Option.get (find game id)).pos in
    (x, y)
  in
  let same_cell = meet (1, 1) (1, 0) [ (1, `Up) ] in
  check "safe next to it" (role same_cell 1 = Human && place same_cell 1 = (1, 0));
  let crossed = meet (1, 1) (1, 0) [ (1, `Up); (4, `Down) ] in
  check "safe when swapping" (role crossed 1 = Human && place crossed 4 = (1, 1));
  let coming = meet (2, 0) (3, 0) [ (4, `Left) ] in
  check "zombies don't come in" (role coming 1 = Human && place coming 4 = (3, 0));
  let deeper = meet (7, 7) (1, 1) [ (4, `Up) ] in
  check "nor go further in, they walk out" (place deeper 4 = (1, 2));
  let leaving = meet (7, 7) (1, 1) [ (4, `Right) ] in
  check "but they can leave" (place leaving 4 = (2, 1));
  (* It goes a step further every 10 seconds. *)
  let how_far game =
    List.length (List.filter (fun x -> Game.in_daylight game { x = x + 1; y = 0; z = 0 }) (List.init 11 Fun.id))
  in
  let lit_at = List.map (fun n -> how_far (wait n (meet (7, 7) (3, 0) []))) [ 0; 8; 9; 18; 19; 60 ] in
  check "it spreads" (lit_at = [ 2; 2; 3; 3; 4; 4 ]);
  let caught = wait 9 (meet (7, 7) (3, 0) []) in
  check "there when it came" (place caught 4 = (3, 0));
  check "they walk out by themselves" (place (step caught []) 4 = (3, 1));
  check "whatever they want" (place (step caught [ (4, `Left) ]) 4 = (3, 1));
  let left = step caught [ (4, `Right) ] in
  check "out of it" (place left 4 = (4, 0));
  check "and not back" (place (step left [ (4, `Left) ]) 4 = (4, 0));
  let outside = meet (3, 0) (4, 0) [ (4, `Left) ] in
  check "no light, no safety" (role outside 1 = Zombie);
  check "the others are still in" (not (Game.is_over game));
  check "someone to watch" (Option.is_some (Game.to_watch game));
  let end_ = step game [] ~elapsed:(float default.time_limit) in
  check "over" (Game.is_over end_);
  let result fate = { Game.fate; escaped = 1; infected = 0; left_behind = 5; first_zombies = 1; catches = 0 } in
  check "each their own result"
    (Game.result end_ 6 = result Escaped
     && Game.result end_ 1 = result Left_behind
     && Game.result end_ 4 = result First_zombie);
  (* What is on another floor is by the staircase. *)
  let far = { upstairs with role = Zombie; pos = { x = 9; y = 0; z = 0 } } in
  let level =
    Level.init ~width:12 ~height:8 ~floors:2 (fun { x; y; z } ->
      match (x, y, z) with
      | 1, 1, 1 -> Generator
      | 9, 7, 0 -> Stairs_up
      | _ -> Empty)
  in
  let game, _ = make_noise default level [ far; zombie ] in
  check "by the stairs" ((status game 3).noise = Some (By_stairs_up, 0, 1))
;;

(* As generated: up from 3,2 to the same place, on the way down. *)
let test_stairs () =
  let level =
    Level.init ~width:8 ~height:8 ~floors:2 (fun { x; y; z } ->
      match (x, y, z) with
      | 3, 2, 0 -> Stairs_up
      | 3, 2, 1 -> Stairs_down
      | _ -> Empty)
  in
  let start ?(role = Game.Human) id (x, y, z) = { Game.id; role; pos = { x; y; z } } in
  let place game id =
    let { Level.x; y; z } = (Option.get (find game id)).pos in
    (x, y, z)
  in
  let make ?(level = level) players =
    Game.make_unsafe (rules { default with width = 8; height = 8 }) level players
  in
  let step ?(acts = []) game moves =
    Game.step
      game
      ~moves:(fun id -> List.assoc_opt id moves)
      ~acts:(fun id -> List.mem id acts)
      ~elapsed:0.
  in
  let play ?level from moves =
    let game = ref (make ?level [ start 1 from ]) in
    List.map
      (fun move ->
        game := step !game (Option.to_list (Option.map (fun move -> (1, move)) move));
        place !game 1)
      moves
  in
  let held move n = List.init n (fun _ -> Some move) in
  let from start move = List.hd (play start [ Some move ]) in
  let up = (3, 2, 1)
  and down = (3, 2, 0) in
  let sides = [ (3, 1, `Down); (3, 3, `Up); (2, 2, `Right); (4, 2, `Left) ] in
  check "up from every side" (List.for_all (fun (x, y, move) -> from (x, y, 0) move = up) sides);
  check "down from every side" (List.for_all (fun (x, y, move) -> from (x, y, 1) move = down) sides);
  check "straight on" (play (3, 1, 0) (held `Down 3) = [ up; (3, 3, 1); (3, 4, 1) ]);
  check "not by standing there" (play (3, 1, 0) (Some `Down :: List.init 9 (fun _ -> None)) = List.init 10 (fun _ -> up));
  check "back at once"
    (play (3, 1, 0) [ Some `Down; Some `Up; Some `Down; Some `Up ] = [ up; (3, 1, 1); down; (3, 1, 0) ]);
  let walled =
    Level.init ~width:8 ~height:8 ~floors:2 (fun pos ->
      if (pos.x, pos.y, pos.z) = (3, 3, 1) then Wall else Level.tile level pos)
  in
  check "against a wall" (play ~level:walled (3, 1, 0) (held `Down 4) = [ up; up; up; up ]);
  let tower =
    Level.init ~width:8 ~height:8 ~floors:3 (fun { x; y; z } ->
      match (x, y, z) with
      | 3, 2, 0 | 3, 0, 1 -> Stairs_up
      | 3, 2, 1 | 3, 0, 2 -> Stairs_down
      | _ -> Empty)
  in
  check "on to the next floor"
    (play ~level:tower (3, 3, 0) (held `Up 3) = [ up; (3, 1, 1); (3, 0, 2) ]);
  let role game id = (Option.get (find game id)).role in
  let zombie = start ~role:Zombie 2 in
  (* A staircase is no shelter for who stands on it. *)
  let caught = step (make [ start 1 down; zombie (3, 1, 0) ]) [ (2, `Down) ] in
  check "caught on it" (role caught 1 = Zombie && place caught 1 = down && place caught 2 = up);
  check "that counts" ((Game.result caught 2).catches = 1);
  let lunged = step ~acts:[ 2 ] (make [ start 1 down; zombie (3, 0, 0) ]) [ (2, `Down) ] in
  check "by a lunge" (role lunged 1 = Zombie && place lunged 2 = up);
  let guarded = make [ start 1 (3, 1, 0); zombie down ] in
  check "nor a way past who guards it" (role (step guarded [ (1, `Down) ]) 1 = Zombie);
  check "unless they left" (role (step guarded [ (1, `Down); (2, `Right) ]) 1 = Human);
  let crossing = make [ start 1 (3, 1, 0); zombie (3, 1, 1) ] in
  check "nobody slips past" (role (step crossing [ (1, `Down); (2, `Down) ]) 1 = Zombie);
  check "who is on the other end waits there"
    (role (step (make [ start 1 (2, 2, 1); zombie (3, 1, 0) ]) [ (2, `Down) ]) 1 = Human)
;;

(* Light goes around walls, and zombies always have another way than through it. *)
let test_barricades () =
  let rules tick_delta = rules { default with width = 9; height = 8; tick_delta } in
  (* A corridor with a shelf in the middle. *)
  let level =
    Level.init ~width:9 ~height:8 ~floors:1 (fun { x; y; _ } ->
      match (x, y) with
      | 4, 0 -> Shelf
      | _, 0 -> Empty
      | _ -> Wall)
  in
  let make ?(tick_delta = 1.) = Game.make_unsafe (rules tick_delta) level in
  let canvas = Game.canvas () in
  let step ?(acts = []) game moves =
    Game.step
      game
      ~moves:(fun id -> List.assoc_opt id moves)
      ~acts:(fun id -> List.mem id acts)
      ~elapsed:1.
  in
  let x game id = (Option.get (find game id)).pos.x in
  let shelf game =
    let from = x game 1 in
    let found = ref None in
    View.iter (Option.get (Game.view game canvas 1)) ~f:(fun ~x ~y tile ->
      if (from + x, y) = (4, 0) then found := Some tile);
    Option.get !found
  in
  let planks planks = View.Barricade { planks } in
  let zombie = player 2 Zombie
  and human = player 1 Human in
  let chase = make [ human 4 0; zombie 2 0 ] in
  check "standing" (shelf (step (make [ human 5 0; zombie 2 0 ]) []) = Shelf);
  let past = step (make [ human 7 0; zombie 3 0 ]) [ (2, `Right) ] in
  check "anyone walks past it" (x past 2 = 4 && x (step past [ (2, `Right) ]) 2 = 5);
  (* It falls before anyone moves. *)
  let dropped = step chase ~acts:[ 1 ] [ (1, `Right); (2, `Right) ] in
  check "falls" (x dropped 1 = 5 && x dropped 2 = 3 && shelf dropped = planks 3);
  let once = step dropped [ (2, `Right) ] in
  check "in the way" (x once 2 = 3 && shelf once = planks 2);
  let nearly = step once [ (2, `Right) ] in
  check "nearly" (shelf nearly = planks 1);
  let twice = step nearly ~acts:[ 1 ] [ (2, `Right) ] in
  check "broken" (x twice 2 = 3 && shelf twice = Floor);
  let through = step twice [ (2, `Right) ] in
  check "not in the way any more" (x through 2 = 4);
  let late = step twice ~acts:[ 1 ] [] in
  check "falls only once" (shelf late = Floor);
  let climbs = step dropped [ (1, `Left) ] in
  check "humans climb it, and are safe there" (x climbs 1 = 4 && role climbs 1 = Human);
  let on_top = step (step climbs [ (2, `Right) ]) [ (2, `Right) ] in
  check "for as long as it holds" (role on_top 1 = Human);
  let jumps = step on_top [ (2, `Right) ] in
  check "until it is broken" (role jumps 1 = Zombie);
  check "one catch" ((Game.result jumps 2).catches = 1);
  let far = step (make [ human 6 0; zombie 2 0 ]) ~acts:[ 1; 2 ] [] in
  check "only from near" (shelf far = Shelf);
  let near = step (make [ human 5 0; zombie 3 0 ]) ~acts:[ 2 ] [] in
  check "only by humans" (shelf near = Shelf);
  let on_it = step (make [ human 5 0; zombie 4 0 ]) ~acts:[ 1 ] [ (1, `Right) ] in
  check "not on a zombie" (role on_it 1 = Human && Iarray.for_all (fun (s : Game.shelf) -> s.state = Standing) on_it.shelves);
  let alone = step (make [ human 5 0; zombie 0 0 ]) ~acts:[ 1 ] [] in
  let waited = step (step alone []) [] in
  check "it holds when nobody breaks it" (shelf waited = planks 3);
  let fast = step (make ~tick_delta:0.5 [ human 5 0; zombie 3 0 ]) ~acts:[ 1 ] [] in
  let rec see n game = if n = 0 then [] else shelf game :: see (n - 1) (step game []) in
  check "four seconds"
    (see 8 fast
     = [ planks 3; planks 3; planks 2; planks 2; planks 2; planks 1; planks 1; Floor ]);
  let crowd = make [ human 5 0; zombie 3 0; { (zombie 3 0) with id = 3 }; { (zombie 3 0) with id = 4 } ] in
  check "faster together" (shelf (step (step crowd ~acts:[ 1 ] []) []) = Floor);
  let four = List.init 4 (fun i -> { (zombie 3 0) with id = 2 + i }) in
  let crowd = make ~tick_delta:0.5 (human 5 0 :: four) in
  check "three at most" (see 3 (step crowd ~acts:[ 1 ] []) = [ planks 2; planks 1; Floor ])
;;

let test_lunges () =
  let rules = rules { default with width = 14; height = 8; number_of_floor = 2; tick_delta = 1. } in
  (* A corridor with a place to step aside, a shelf, and a staircase near the end. *)
  let level =
    Level.init ~width:14 ~height:8 ~floors:2 (fun { x; y; z } ->
      match (x, y, z) with
      | 9, 0, 0 -> Shelf
      | 12, 0, 0 -> Stairs_up
      | 13, 0, 0 -> Wall
      | _, 0, _ | 3, 1, 0 -> Empty
      | _ -> Wall)
  in
  let make = Game.make_unsafe rules level in
  let canvas = Game.canvas () in
  let step ?(acts = [ 2 ]) game moves =
    Game.step
      game
      ~moves:(fun id -> List.assoc_opt id moves)
      ~acts:(fun id -> List.mem id acts)
      ~elapsed:1.
  in
  let at game id =
    let { Level.x; y; z } = (Option.get (find game id)).pos in
    (x, y, z)
  in
  let zombie = player 2 Zombie
  and human = player 1 Human in
  let countdown game = (View.status (Option.get (Game.view game canvas 2))).countdown in
  let run = [ (1, `Right); (2, `Right) ] in
  let is_caught game = role game 1 = Zombie in
  let alone = make [ human 11 0; zombie 0 0 ] in
  check "ready" (countdown alone = 0);
  let once = step alone [ (2, `Right) ] in
  check "two cells" (at once 2 = (2, 0, 0) && countdown once = 4);
  let rec go_on n game = if n = 0 then game else go_on (n - 1) (step game [ (2, `Right) ]) in
  check "then one" (at (go_on 4 once) 2 = (6, 0, 0) && countdown (go_on 4 once) = 0);
  check "until they are rested" (at (go_on 5 once) 2 = (8, 0, 0));
  check "without asking, a step" (at (step ~acts:[] alone [ (2, `Right) ]) 2 = (1, 0, 0));
  check "nowhere to go yet" (at (step alone []) 2 = (0, 0, 0) && countdown (step alone []) = 0);
  let faces = step ~acts:[] alone [ (2, `Right) ] in
  check "straight on" (at (step faces []) 2 = (3, 0, 0));
  check "humans don't" (at (step ~acts:[ 1 ] (make [ human 3 0; zombie 0 0 ]) run) 1 = (4, 0, 0));
  (* Who is caught, one cell ahead or two. *)
  let near = make [ human 3 0; zombie 2 0 ] in
  check "who runs is caught" (is_caught (step near run));
  check "not without it" (not (is_caught (step ~acts:[] near run)));
  let still = step near [ (2, `Right) ] in
  check "on the way" (is_caught still && at still 2 = (4, 0, 0));
  check "one catch" ((Game.result still 2).catches = 1);
  let aside = step near [ (1, `Down); (2, `Right) ] in
  check "who steps aside is not" ((not (is_caught aside)) && at aside 1 = (3, 1, 0));
  check "nor who jumps past" (is_caught (step near [ (1, `Left); (2, `Right) ]));
  let further = make [ human 4 0; zombie 2 0 ] in
  check "further" (not (is_caught (step further run)));
  check "who comes closer" (is_caught (step further [ (1, `Left); (2, `Right) ]));
  check "at the end" (is_caught (step further [ (2, `Right) ]));
  let caught_twice = step near run in
  check "newcomers rest too"
    ((View.status (Option.get (Game.view caught_twice canvas 1))).countdown = 4);
  (* What stops them, without a need to rest if it was no more than a step. *)
  let wall = step (make [ human 11 0; zombie 3 0 ]) [ (2, `Down) ] in
  check "a wall" (at wall 2 = (3, 1, 0) && countdown wall = 0);
  let shelf = make [ human 10 0; zombie 7 0 ] in
  check "past a shelf" (at (step shelf [ (2, `Right) ]) 2 = (9, 0, 0));
  let fallen = step ~acts:[ 1; 2 ] shelf [ (2, `Right) ] in
  check "not a barricade" (at fallen 2 = (8, 0, 0) && countdown fallen = 0);
  check "nor across it" (at (step fallen [ (2, `Right) ]) 2 = (8, 0, 0));
  let by_stairs = step (make [ human 0 0; zombie 10 0 ]) [ (2, `Right) ] in
  check "up the stairs" (at by_stairs 2 = (12, 0, 1) && countdown by_stairs = 4);
  let one_away = step (make [ human 0 0; zombie 11 0 ]) [ (2, `Right) ] in
  check "not beyond them" (at one_away 2 = (12, 0, 1) && countdown one_away = 0)
;;

let test_daylight () =
  let level =
    Level.init ~width:8 ~height:8 ~floors:1 (fun { x; y; _ } ->
      match (x, y) with
      | 0, 0 -> Exit
      | 1, (0 | 1) -> Wall
      | _ -> Empty)
  in
  let game = Game.make_unsafe (rules { default with width = 8; height = 8 }) level [] in
  (* There is no generator to repair. *)
  let is_lit x y = Game.in_daylight game { x; y; z = 0 } in
  check "light" (is_lit 0 1 && is_lit 0 2 && not (is_lit 0 3));
  check "not through walls" (not (is_lit 2 0 || is_lit 2 1 || is_lit 1 2));
  let locked_in = ref 0
  and dark = ref 0 in
  for _ = 1 to 300 do
    let level = Building.generate ~rng (rules default) in
    let exits = Iarray.to_list (Level.find_all level Exit) in
    let light = Level.distances level exits ~up_to:Rules.daylight in
    let is_dark ({ x; y; z } as pos : Level.pos) =
      z = 0
      && Level.walkable (Level.tile level pos)
      && Level.distance level light ~x ~y ~z = Level.far
    in
    let reached = Hashtbl.create 400 in
    let rec walk = function
      | [] -> ()
      | (pos : Level.pos) :: rest when is_dark pos && not (Hashtbl.mem reached pos) ->
        Hashtbl.add reached pos ();
        let { Level.x; y; _ } = pos in
        walk
          ({ pos with x = x - 1 }
           :: { pos with x = x + 1 }
           :: { pos with y = y - 1 }
           :: { pos with y = y + 1 }
           :: rest)
      | _ :: rest -> walk rest
    in
    let cells = List.filter is_dark (positions level) in
    walk [ List.nth cells (List.length cells / 2) ];
    dark := !dark + List.length cells;
    locked_in := !locked_in + List.length cells - Hashtbl.length reached
  done;
  (* A corner may be left out, when there is no wall to open. *)
  check
    (Printf.sprintf "zombies are free: %d of %d" !locked_in !dark)
    (!locked_in * 1000 < !dark)
;;

(* Nobody gets there faster than who does nothing but follow the arrow. When the best is to
   take a staircase back, they walk off it first. *)
(* A staircase is only worth it if it is shorter: it could be the one they have just taken. *)
(* Lost zombies smell the nearest human, for a while and not exactly. *)
let test_scent () =
  let rules = rules { default with width = 20; height = 20; number_of_floor = 3; tick_delta = 1. } in
  let level =
    Level.init ~width:20 ~height:20 ~floors:3 (fun { x; y; z } ->
      match (x, y, z) with
      | 2, 10, (0 | 1) -> Stairs_up
      | 2, 10, _ | 17, 10, 1 -> Stairs_down
      | 8, 10, 0 -> Wall
      | 19, 0, 2 -> Generator
      | _ -> Empty)
  in
  let at id (role : Game.role) x y z = { Game.id; role; pos = { x; y; z } } in
  let canvas = Game.canvas () in
  let scent game id = (View.status (Option.get (Game.view game canvas id))).scent in
  let stairs game id = (View.status (Option.get (Game.view game canvas id))).stairs in
  let zombie = at 1 Zombie 10 10 0 in
  (* What each tick brings to who doesn't move. *)
  let wait ?(level = level) ?(until = 40) players =
    let rec go game tick =
      if tick > until
      then []
      else (
        let game = step game [] in
        let now = scent game 1 in
        now :: go game (tick + 1))
    in
    go (Game.make_unsafe rules level players) 1
  in
  let smelled scents = List.sort_uniq compare (List.filter_map Fun.id scents) in
  let far = [ zombie; at 2 Human 19 11 0 ] in
  let when_ scents =
    List.concat (List.mapi (fun i s -> if Option.is_some s then [ i + 1 ] else []) scents)
  in
  (* The first tick is when they had not started. *)
  check "for 2 s every 15 s" (when_ (wait far) = [ 16; 17; 31; 32 ]);
  let all_works = Level.init ~width:20 ~height:20 ~floors:1 (fun _ -> Empty) in
  check
    "every 6 s once the exits are open"
    (when_ (wait ~level:all_works ~until:20 far) = [ 7; 8; 13; 14; 19; 20 ]);
  let arcs =
    [ (19, 11, View.Right); (10, 1, Up_right); (15, 1, Up_right); (5, 1, Up_left);
      (1, 9, Left); (1, 18, Down_left); (12, 19, Down_right); (19, 3, Right); (19, 2, Up_right); (19, 19, Down_right)
    ]
  in
  List.iter
    (fun (x, y, arc) ->
      let smelled = smelled (wait [ zombie; at 2 Human x y 0 ]) in
      check (Printf.sprintf "arc to %d %d" x y) (smelled = [ (Straight, arc) ]))
    arcs;
  check "close, even behind a wall" (smelled (wait [ zombie; at 2 Human 7 10 0 ]) = []);
  check "as far as they see" (smelled (wait [ zombie; at 2 Human 14 10 0 ]) = []);
  check "not further" (smelled (wait [ zombie; at 2 Human 15 10 0 ]) = [ (Straight, Right) ]);
  check
    "the nearest"
    (smelled (wait [ zombie; at 2 Human 1 10 0; at 3 Human 10 16 0; at 4 Human 18 10 0 ])
     = [ (Straight, Down_right) ]);
  check
    "this floor first"
    (smelled (wait [ zombie; at 2 Human 10 10 1; at 3 Human 10 1 0 ]) = [ (Straight, Up_right) ]);
  check "upstairs" (smelled (wait [ zombie; at 2 Human 19 10 1 ]) = [ (By_stairs_up, Left) ]);
  check "two floors up" (smelled (wait [ zombie; at 2 Human 19 1 2 ]) = [ (By_stairs_up, Left) ]);
  check
    "downstairs, by the closest"
    (smelled (wait [ at 1 Zombie 13 10 1; at 2 Human 1 1 0 ]) = [ (By_stairs_down, Right) ]);
  check "not for humans" (smelled (wait [ at 1 Human 10 10 0; at 2 Zombie 19 10 0 ]) = []);
  (* The staircase to take stays, once they are lost, but only if it could show. *)
  let glows players =
    let rec go game tick =
      if tick > 40
      then []
      else (
        let game = step game [] in
        let now = stairs game 1 in
        (tick, now) :: go game (tick + 1))
    in
    go (Game.make_unsafe rules level players) 1
  in
  let is_there place players =
    List.for_all
      (fun (tick, stairs) -> stairs = if tick >= 16 then Some place else None)
      (glows players)
  and is_never players = List.for_all (fun (_, stairs) -> stairs = None) (glows players) in
  check "stairs up" (is_there (-8, 0) [ zombie; at 2 Human 19 10 1 ]);
  check "stairs down" (is_there (4, 0) [ at 1 Zombie 13 10 1; at 2 Human 1 1 0 ]);
  check "none on the same floor" (is_never [ zombie; at 2 Human 19 11 0 ]);
  check "too far to show" (is_never [ at 1 Zombie 13 10 0; at 2 Human 19 10 1 ]);
  check "nor for humans" (is_never [ at 1 Human 10 10 0; at 2 Zombie 19 10 1 ]);
  (* Meeting someone starts it all again. *)
  let game = ref (Game.make_unsafe rules level [ at 1 Zombie 10 10 0; at 2 Human 15 10 0 ]) in
  let go moves = game := step !game moves in
  for _ = 1 to 10 do go [] done;
  go [ (2, `Left) ];
  go [ (2, `Right) ];
  for _ = 1 to 13 do
    go [];
    check "not lost yet" (scent !game 1 = None)
  done;
  go [];
  check "lost again" (scent !game 1 = Some (Straight, Right))
;;

(* Everyone gets the seed of the game, in their first view. *)
let test_seed () =
  let canvas = Game.canvas () in
  let games = List.init 20 (fun _ -> Game.start ~rng (rules default) [ 1; 2 ]) in
  let motion ?last_seen_from game id =
    View.motion (Option.get (Game.view ?last_seen_from game canvas id))
  in
  List.iter
    (fun (game : Game.t) ->
      let after = step game [ (1, `Up); (2, `Left) ] in
      List.iter
        (fun id ->
          let is_first motion =
            match (motion : View.motion) with
            | Elsewhere { seed; _ } -> seed = game.seed
            | Moved _ -> false
          in
          check "the seed" (is_first (motion game id));
          check "the same later" (is_first (motion after id));
          let last_seen_from = (Option.get (find game id)).pos in
          check
            "only at first"
            (match motion ~last_seen_from after id with
             | Moved _ -> true
             | Elsewhere _ -> false))
        [ 1; 2 ])
    games;
  let seeds = List.sort_uniq compare (List.map (fun (game : Game.t) -> game.seed) games) in
  check "games differ" (List.length seeds > 15)
;;

(* What players get is enough to see the same stains, not to know where they are. *)
let test_places () =
  let rules = rules { default with width = 30; height = 30; number_of_floor = 1 } in
  let level = Level.empty rules in
  let canvas = Game.canvas () in
  let place ~shift id places =
    let players = List.mapi (fun i (x, y) -> player i Human x y) places in
    let game = Game.make_unsafe ~shift rules level players in
    match View.motion (Option.get (Game.view game canvas id)) with
    | Elsewhere { place; _ } -> (place mod 12, place / 12)
    | Moved _ -> failwith "moved from nowhere"
  in
  let shifts = List.init 120 Fun.id in
  for _ = 1 to 100 do
    let ((x, y) as a) = (int 30, int 30)
    and ((x', y') as b) = (int 30, int 30) in
    (* Alone: whatever the place, each shift gives something else, so nothing is known. *)
    let seen = List.sort_uniq compare (List.map (fun shift -> place ~shift 0 [ a ]) shifts) in
    check "it could be anywhere" (List.length seen = 120);
    (* Together: only the distance, modulo the pattern. *)
    let modulo a b = ((a mod b) + b) mod b in
    List.iter
      (fun shift ->
        let px, py = place ~shift 0 [ a; b ]
        and px', py' = place ~shift 1 [ a; b ] in
        check
          "how far, but for whole patterns"
          (modulo (px' - px) 12 = modulo (x' - x) 12 && modulo (py' - py) 10 = modulo (y' - y) 10))
      shifts
  done;
  let shifts = List.init 400 (fun _ -> (Game.start ~rng rules [ 1; 2 ]).shift) in
  check "all shifts" (List.length (List.sort_uniq compare shifts) > 100)
;;

let is_next (a : Level.pos) (b : Level.pos) =
  a.z = b.z && abs (a.x - b.x) + abs (a.y - b.y) = 1
;;

let test_ties () =
  let canvas = Game.canvas () in
  let ties = ref 0 in
  for _ = 1 to 40 do
    let level = Building.generate ~rng (rules default) in
    let noisy = Iarray.get (Level.find_all level Generator) 0 in
    let places =
      List.filter
        (fun pos -> Level.tile level pos = Empty && not (is_next pos noisy))
        (positions level)
    in
    let game, _ =
      make_noise default level (List.mapi (fun id pos -> { Game.id; role = Zombie; pos }) places)
    in
    let ways = (Iarray.get game.generators 0).ways in
    let look id (pos : Level.pos) =
      let steps ({ x; y; z } : Level.pos) = Level.steps level ways ~x ~y ~z in
      let by_stairs, on_foot =
        List.map (Level.next_to pos) [ `Up; `Down; `Left; `Right ]
        |> List.filter (fun c ->
          Level.walkable (Level.tile level c) && steps c = steps pos - 1)
        |> List.partition (fun c -> List.mem (Level.tile level c) [ Stairs_up; Stairs_down ])
      in
      if by_stairs <> [] && on_foot <> []
      then (
        incr ties;
        let view = Option.get (Game.view game canvas id) in
        let _, dx, dy = Option.get (View.status view).noise in
        let ahead = { pos with x = pos.x + dx; y = pos.y + dy } in
        check "on foot if it is as short" (not (List.mem ahead by_stairs)))
    in
    List.iteri look places
  done;
  check (Printf.sprintf "%d ties" !ties) (!ties > 5)
;;

let test_arrows () =
  let canvas = Game.canvas () in
  let shortest = ref 0
  and walked = ref 0
  and climbed = ref 0 in
  for _ = 1 to 150 do
    let config = { default with map = [| `Rooms; `Maze; `Cave; `Warehouse; `Mixed |].(int 5) } in
    let level = Building.generate ~rng (rules config) in
    let noisy = Iarray.get (Level.find_all level Generator) 0 in
    let places =
      List.filter
        (fun pos -> Level.tile level pos = Empty && not (is_next pos noisy))
        (positions level)
      |> Array.of_list
    in
    let start = { Game.id = 1; role = Zombie; pos = places.(int (Array.length places)) } in
    let game, _ = make_noise config level [ start ] in
    let least = Hashtbl.find (steps_to level [ noisy ]) start.pos in
    let rec walk game count =
      let pos = (Option.get (find game 1)).pos in
      if is_next pos noisy
      then count
      else (
        check "it takes for ever" (count < 200);
        let noise = (View.status (Option.get (Game.view game canvas 1))).noise in
        check "an arrow" (check_noise level pos [ noisy ] noise);
        let _, dx, dy = Option.get noise in
        let across = if dx > 0 then `Right else `Left
        and down = if dy > 0 then `Down else `Up in
        let moves =
          if dy = 0
          then [ across ]
          else if dx = 0
          then [ down ]
          else if count mod 2 = 0
          then [ across; down ]
          else [ down; across ]
        in
        (* The other one if there is a wall. *)
        let after = List.map (fun move -> step game [ (1, move) ]) moves in
        let game' =
          match List.find_opt (fun after -> (Option.get (find after 1)).pos <> pos) after with
          | Some after -> after
          | None -> failwith "the arrow points to a wall"
        in
        if (Option.get (find game' 1)).pos.z <> pos.z then incr climbed;
        walk game' (count + 1))
    in
    walked := !walked + walk game 0;
    shortest := !shortest + least - 1
  done;
  check
    (Printf.sprintf "%d instead of %d, %d stairs" !walked !shortest !climbed)
    (!walked = !shortest && !climbed > 20)
;;

let test_flares () =
  let rules = rules { default with width = 24; height = 9; repair = `Wires } in
  let rows =
    [ "E......................."; "........................"; "........................";
      "........................"; "..........G............."; "........................";
      "...........====........."; "........................"; "..........S.............";
    ]
  in
  let level =
    Level.init ~width:24 ~height:9 ~floors:2 (fun { x; y; z } ->
      match (List.nth rows y).[x] with
      | 'E' when z = 0 -> Exit
      | 'G' when z = 0 -> Generator
      | 'S' when z = 0 -> Shelf
      | '=' when z = 0 -> Glass
      | _ when (x, y, z) = (23, 8, 0) -> Stairs_up
      | _ -> Empty)
  in
  let canvas = Game.canvas () in
  let status game id = View.status (Option.get (Game.view game canvas id)) in
  let scene game id = Scene.of_view (Option.get (Game.view game canvas id)) in
  let action game id = News.action (scene game id) in
  let place game id = (Option.get (find game id)).pos in
  let step ?(acts = []) game moves =
    Game.step
      game
      ~acts:(fun id -> List.mem id acts)
      ~moves:(fun id -> List.assoc_opt id moves)
      ~elapsed:0.
  in
  let rec wait n game = if n = 0 then game else wait (n - 1) (step game []) in
  let make players = Game.make_unsafe rules level players in
  let camper_at x y = player 2 Zombie x y in
  let far = player 1 Human 16 4
  and close = player 1 Human 15 4
  and camper = player 2 Zombie 11 4
  and beside = player 3 Zombie 9 5
  and outside = player 4 Zombie 4 4 in
  let game = make [ far; camper ] in
  check "too far" ((status game 1).flare = Kept && action game 1 = None);
  let advice game id = News.advice (Scene.of_view (Option.get (Game.view game canvas id))) in
  check "why not" (advice game 1 = Some "Flares need a broken generator");
  let repaired = Game.make_unsafe rules (Level.init ~width:24 ~height:9 ~floors:2 (fun _ -> Empty)) in
  check "or an exit" (advice (repaired [ far; camper ]) 1 = Some "Flares need an exit in sight");
  check "only when it matters" (advice (make [ far ]) 1 = None);
  check "not for one nobody sees" (advice (make [ far; camper_at 23 4 ]) 1 = None);
  check "nothing is thrown" ((step ~acts:[ 1 ] game []).flares = []);
  check "never for zombies" ((status game 2).flare = No_flare);
  let game = make [ close; camper; beside; outside ] in
  check "in range" ((status game 1).flare = Urgent && action game 1 = Some Throw_flare);
  let stands_out game id = List.mem (News.Notice, "1 flare") (News.labels (scene game id)) in
  check "it stands out" (stands_out game 1);
  check "not from upstairs"
    ((status (make [ { close with pos = { close.pos with z = 1 } } ]) 1).flare = Kept);
  check "not through glass" ((status (make [ player 1 Human 12 8 ]) 1).flare = Kept);
  let by_shelf = make [ player 1 Human 10 7 ] in
  check "the shelf first" (action by_shelf 1 = Some Drop_shelf);
  let dropped = step ~acts:[ 1 ] by_shelf [] in
  check "not both" (dropped.flares = [] && (status dropped 1).flare <> No_flare);
  let by_panel = Game.make_unsafe ~seed:3 rules level [ player 1 Human 10 3; player 5 Human 10 5;
                                                       player 6 Human 9 4; player 7 Human 11 4 ] in
  List.iter
    (fun id ->
      let is_there = (status by_panel id).task <> No_task in
      check "the panel first" (action by_panel id = Some (if is_there then Open_panel else Throw_flare));
      check "it only stands out then" (stands_out by_panel id <> is_there);
      check "nor both" ((step ~acts:[ id ] by_panel []).flares = [] = is_there);
      (* Unless a zombie comes. *)
      let { Level.x; y; _ } = place by_panel id in
      let zombie = camper_at (x + (2 * (x - 10))) (y + (2 * (y - 4))) in
      let raided_by zombie = Game.make_unsafe ~seed:3 rules level (zombie :: by_panel.players) in
      let raided = raided_by zombie in
      check "the flare first" ((status raided id).flare = Urgent && action raided id = Some Throw_flare);
      let thrown = step ~acts:[ id ] raided [] in
      check "it is thrown" (List.length thrown.flares = 1);
      check "then the panel" (action thrown id = if is_there then Some Open_panel else None);
      let upstairs = raided_by { zombie with pos = { zombie.pos with z = 1 } } in
      check "not for those upstairs" ((status upstairs id).flare = In_range))
    [ 1; 5; 6; 7 ];
  let thrown = step ~acts:[ 1 ] game [] in
  check "only one each" ((status thrown 1).flare = No_flare && (step ~acts:[ 1 ] thrown []).flares = thrown.flares);
  check "nobody else can aim at it"
    ((status (step ~acts:[ 1 ] (make [ close; player 5 Human 14 3 ]) []) 5).flare = Kept);
  check "they see it come" ((status thrown 2).under = Fuse_light && (status thrown 4).under = Floor);
  check "nothing yet" (not (Game.is_blind (wait 4 thrown) 2));
  (* Three seconds, and one of them runs. *)
  let rec run n game = if n = 0 then game else run (n - 1) (step game [ (2, `Right) ]) in
  let lit = run 5 (Game.remove_player thrown 1) in
  check "it was enough" ((place lit 2).x = 16 && not (Game.is_blind lit 2));
  check "too late for the other" (Game.is_blind lit 3 && (status lit 3).countdown = 20);
  check "it shines" ((status lit 3).under = Flare_light);
  check "kept out" ((place (step lit [ (2, `Left); (4, `Right) ]) 2).x = 16);
  check "even by a lunge" ((place (step ~acts:[ 2 ] lit [ (2, `Left) ]) 2).x = 16);
  check "that is all" (not (Game.is_blind (wait 1 lit) 4));
  let alone = wait 5 (step ~acts:[ 1 ] (make [ far ]) [ (1, `Left) ]) in
  check "too far then" (alone.flares = []);
  let alone = wait 5 (step ~acts:[ 1 ] (make [ close ]) [ (1, `Right) ]) in
  let is_in game = (status game 1).under = Flare_light in
  check "humans go in" ((not (is_in alone)) && is_in (step alone [ (1, `Left) ]));
  let was_there = place lit 3 in
  let is_lit game = Game.in_flare game was_there in
  check "for 10 seconds" (is_lit (wait 19 lit) && not (is_lit (wait 20 lit)));
  check "then they come back" ((place (step (wait 20 lit) [ (2, `Left) ]) 2).x = 15);
  check "for 20 seconds" (Game.is_blind (wait 39 lit) 3 && not (Game.is_blind (wait 40 lit) 3));
  (* At first they run away, wherever they want to go, by the shortest way. *)
  let from_flare { Level.x; y; _ } = Float.hypot (float (x - 10)) (float (y - 4)) in
  let rec flee ?move n game =
    if n = 0
    then game
    else (
      let there = place game 3 in
      let move = Option.value move ~default:(if there.x < 10 then `Right else `Left) in
      let after = step ~acts:[ 3 ] game [ (3, move) ] in
      let now = place after 3 in
      check "a step at most" (abs (now.x - there.x) + abs (now.y - there.y) <= 1);
      check "one towards the dark" ((not (Game.in_flare lit there)) || now <> there);
      flee ~move (n - 1) after)
  in
  let news game after =
    let before = scene game 3 in
    let view = Game.view ~last_seen_from:(place game 3) after canvas 3 in
    News.between (Some before) (Scene.of_view ~before (Option.get view))
  in
  let nearly = flee 9 lit in
  let fled = flee 1 nearly in
  check "they are told" (news nearly fled = Some "Walk again! No catching yet");
  check "once" (news fled (step fled []) = None && news (flee 8 lit) nearly = None);
  let there = place fled 3 in
  check "they are out" (not (Game.in_flare lit there));
  check "and further" (from_flare there > 6.);
  List.iter
    (fun move -> check "the player has no say" (place (flee ~move 10 lit) 3 = there))
    [ `Up; `Down; `Left; `Right ];
  (* Then they go where they want, but not back there, even once it is dark. *)
  let rec go_back n game =
    if n = 0
    then game
    else (
      let { Level.x; y; _ } = place game 3 in
      let move = if x < 10 then `Right else if x > 10 then `Left else if y < 4 then `Down else `Up in
      let after = step ~acts:[ 3 ] game [ (3, move) ] in
      check "kept out all along" (not (Game.in_flare lit (place after 3)));
      go_back (n - 1) after)
  in
  let back = go_back 29 fled in
  let beside_it = place back 3 in
  check "they went" (beside_it <> there && from_flare beside_it < from_flare there);
  let sees_light game id =
    let found = ref false in
    View.iter (Option.get (Game.view game canvas id)) ~f:(fun ~x:_ ~y:_ tile ->
      if tile = Flare_light then found := true);
    !found
  in
  let dark = go_back 12 fled in
  check "only they see why" (sees_light dark 3 && not (sees_light dark 2 || sees_light dark 4));
  check "in words"
    (advice dark 3 = Some "The flare keeps you out" && advice dark 4 = Some "SPACE lunges");
  check "or for how long" (advice back 3 <> None && advice fled 3 = Some "You can't catch for 15 s");
  let again = step (go_back 1 back) [ (3, `Right) ] in
  check "then they can" (Game.in_flare lit (place again 3) && not (Game.is_blind again 3));
  (* Their sight comes back little by little. *)
  let reach game =
    let most = ref 0 in
    View.iter (Option.get (Game.view game canvas 3)) ~f:(fun ~x ~y tile ->
      if tile = Floor then most := max !most (max (abs x) (abs y)));
    !most
  in
  let reaches = List.init 41 (fun n -> reach (wait n lit)) in
  check "blind at first" (List.for_all (( >= ) 1) (List.filteri (fun i _ -> i < 10) reaches));
  check "more and more" (List.sort compare reaches = reaches && List.nth reaches 25 = 2);
  check "then all of it" (List.nth reaches 40 = 4 && List.nth reaches 34 = 3);
  (* The next one doesn't have to wait for them. *)
  let two = make [ close; player 5 Human 14 3; camper; beside ] in
  let lit_twice n = step ~acts:[ 5 ] (wait n (wait 5 (step ~acts:[ 1 ] two []))) [] in
  check "not both at once" (not (List.mem 5 (lit_twice 25).with_flare) && List.mem 5 (lit_twice 19).with_flare);
  let game = make (close :: [ player 3 Zombie 9 1; player 9 Human 13 1 ]) in
  let lit = wait 5 (step ~acts:[ 1 ] game []) in
  check "who is there" (Game.is_blind lit 3);
  let rec chase n game =
    if n > 0
    then (
      (* The human goes to them, on purpose. *)
      let human = Option.get (find game 9)
      and zombie = place game 3 in
      check "still human" (human.role = Human);
      let move =
        if human.pos.x > zombie.x
        then `Left
        else if human.pos.x < zombie.x
        then `Right
        else if human.pos.y > zombie.y
        then `Up
        else `Down
      in
      chase (n - 1) (step game [ (9, move) ]))
  in
  chase 38 lit
;;

(* Whole games of players who go anywhere, on real levels, against the rules written the
   obvious way. *)
let test_objectives () =
  let opened = ref 0
  and escaped = ref 0
  and heard = ref 0
  and refused = ref 0
  and lit = ref 0
  and beats = ref 0
  and drops = ref 0
  and climbed = ref 0
  and broken = ref 0
  and tracked = ref 0
  and rested = ref 0
  and right = ref 0
  and wrong = ref 0
  and solved = ref 0
  and scrambled = ref 0
  and thrown = ref 0
  and wandered = ref 0
  and fled = ref 0
  and shut_out = ref 0
  and spread = ref 0
  and kept_out = ref 0
  and lunged = ref 0 in
  let canvas = Game.canvas () in
  for _ = 1 to 260 do
    let config =
      { (random_config ()) with
        width = 8;
        height = 8;
        tick_delta = 1.;
        max_player_count = 9;
        number_of_floor = 1 + int 2;
        staircases_per_floor = 1;
        map = `Open;
        repair = [| `Breakers; `Wires |].(int 2)
      }
    in
    let game = ref (Game.start ~rng (rules config) (List.init 9 Fun.id)) in
    let level = !game.level in
    let generators = Iarray.to_list (Level.find_all level Generator) in
    let find_generator (game : Game.t) place =
      List.find (fun (g : Game.generator) -> g.place = place) (Iarray.to_list game.generators)
    in
    (* The breakers that someone started to pull. *)
    let pulled = Hashtbl.create 4 in
    (* Which lamps are lit, by where they are. *)
    let lamps_at = Hashtbl.create 4 in
    List.iter
      (fun place ->
        List.iter
          (fun side ->
            let cell = { place with Level.x = place.Level.x + Sides.dx side; y = place.y + Sides.dy side } in
            match Sides.get (Repair.lamps (find_generator !game place).repair) side with
            | No_lamp -> ()
            | Dark | Lit as lamp ->
              check "someone can go there" (List.mem (Level.tile level cell) [ Empty; Shelf ]);
              Hashtbl.add lamps_at place (cell, lamp = Lit))
          Sides.all)
      generators;
    let lamps_of place = Hashtbl.find_all lamps_at place in
    let works place = List.for_all snd (lamps_of place) in
    (* What the breaker at a cell does. *)
    let flip lamps (cell : Level.pos) =
      let is_changed (other : Level.pos) =
        let is_opposite = abs (cell.x - other.x) = 2 || abs (cell.y - other.y) = 2 in
        other = cell || (List.length lamps > 2 && not is_opposite)
      in
      List.map (fun (other, is_lit) -> (other, is_lit <> is_changed other)) lamps
    in
    (* The fewest breakers to flip, by trying more and more. *)
    let rec fewest n states =
      if List.exists (List.for_all snd) states
      then n
      else
        fewest
          (n + 1)
          (List.concat_map (fun lamps -> List.map (fun (cell, _) -> flip lamps cell) lamps) states)
    in
    (* The first tick at which each is no longer heard everywhere. *)
    let loud_until = Hashtbl.create 4 in
    (* Each panel that someone saw, by its generator and its side: how it was at first, and how it is. *)
    let seen = Hashtbl.create 4 in
    let shelves = Iarray.to_list (Level.find_all level Shelf) in
    (* The work to break those that fell. *)
    let fallen = Hashtbl.create 4 in
    let is_blocked place = Option.fold (Hashtbl.find_opt fallen place) ~none:false ~some:(( < ) 0) in
    let catches = Array.make 9 0 in
    let in_light = Array.make 9 0 in
    (* When each can lunge. *)
    let ready = Array.make 9 0 in
    (* When a human last left each cell. *)
    let left = Hashtbl.create 64 in
    let ticks = ref 0 in
    (* What they were thrown onto, what they light, when they start and when they end. *)
    let flares = ref [] in
    let has_flare = Array.init 9 (fun id -> (Option.get (find !game id)).role = Human) in
    (* When each sees again. *)
    let blind_until = Array.make 9 0 in
    let opened_at = ref 0 in
    let sides q = List.map (Level.next_to q) [ `Up; `Down; `Left; `Right ] in
    let is_walkable q = Level.walkable (Level.tile level q) in
    (* How many steps it is to somewhere that [is_goal], through others. *)
    let steps_to is_goal q =
      let rec go n seen cells =
        if List.exists is_goal cells
        then n
        else if cells = [] || n = 40
        then max_int
        else (
          let is_new q = is_walkable q && not (List.mem q seen) in
          let next = List.sort_uniq compare (List.filter is_new (List.concat_map sides cells)) in
          go (n + 1) (next @ seen) next)
      in
      go 0 [ q ] [ q ]
    in
    (* How deep in the light of the day: 1 next to an exit, 2 a step further. *)
    let depths = Hashtbl.create 100 in
    let rec shine n cells =
      if n <= 5
      then (
        let is_new q = is_walkable q && not (Hashtbl.mem depths q) in
        let next = List.sort_uniq compare (List.filter is_new (List.concat_map sides cells)) in
        List.iter (fun q -> Hashtbl.add depths q n) next;
        shine (n + 1) next)
    in
    shine 1 (Iarray.to_list (Level.find_all level Exit));
    let is_day ~at q =
      match Hashtbl.find_opt depths q with
      | None -> false
      | Some depth -> depth <= min 4 (2 + ((at - !opened_at) / 10))
    in
    let lit_by (target : Level.pos) =
      let rec spread cells steps =
        if steps = 0
        then cells
        else (
          let around =
            List.concat_map
              (fun (q : Level.pos) -> List.map (Level.next_to q) [ `Up; `Down; `Left; `Right ])
              cells
          in
          let is_free q = Level.walkable (Level.tile level q) in
          spread (List.sort_uniq compare (cells @ List.filter is_free around)) (steps - 1))
      in
      List.filter
        (fun (q : Level.pos) ->
          Float.hypot (float (q.x - target.x)) (float (q.y - target.y)) < 5.45)
        (spread [ target ] 7)
    in
    let is_under_flare ~at (q : Level.pos) =
      List.exists
        (fun (_, cells, from, until) -> from <= at && at < until && List.mem q cells)
        !flares
    and is_near_fuse ~at q =
      List.exists (fun (_, cells, from, _) -> at < from && List.mem q cells) !flares
    in
    (* Those who were blinded by one, [until] a tick, stay out for that long. *)
    let is_closed ~at ~until q =
      is_under_flare ~at q
      || List.exists
           (fun (_, cells, from, _) ->
             from <= at && at < until && until = from + 20 && List.mem q cells)
           !flares
    in
    let look game = Array.init 9 (Game.view game canvas) in
    let views = ref (look !game) in
    while (not (Game.is_over !game)) && !ticks < 200 do
      incr ticks;
      let before = !game in
      let were_open = before.still_needed = 0 in
      (* Zombies are lazy, so that games last, but not when there is a light to walk into. *)
      let laziness = if before.flares = [] then 12 else 3 in
      let moves id =
        match find before id with
        | Some { role = Zombie; _ } when int laziness > 0 -> None
        | _ when int 3 > 0 -> None
        | _ -> Some (List.nth [ `Up; `Down; `Left; `Right ] (int 4))
      in
      let moves =
        let all = List.init 9 moves in
        List.nth all
      in
      let task_of id =
        Option.fold
          !views.(id)
          ~none:(View.No_task, None)
          ~some:(fun view -> ((View.status view).task, Repairer.next view))
      in
      let tasks = List.init 9 task_of in
      let is_urgent =
        let is_urgent view = (View.status view).flare = Urgent in
        Array.get (Array.map (Option.fold ~none:false ~some:is_urgent) !views)
      in
      let wants =
        List.map
          (function
            | View.Breaker _, Some Repairer.Pull -> int 4 > 0
            | _ -> int 8 = 0)
          tasks
      in
      let wires =
        List.map
          (function
            | View.Panel wiring, _ ->
              (match int 4 with
               | 0 | 1 -> Some (Repairer.solved wiring)
               | 2 -> Some (Panel.press wiring (int 9))
               | _ -> None)
            | _ -> if int 9 = 0 then Some (Panel.make rng `Wires) else None)
          tasks
      in
      let fallen_before = List.filter (Hashtbl.mem fallen) shelves in
      let is_near place (p : Game.player) =
        p.pos.z = place.Level.z && abs (p.pos.x - place.x) + abs (p.pos.y - place.y) <= 1
      in
      List.iter
        (fun place ->
          let is_dropper (p : Game.player) =
            p.role = Human && is_near place p && List.nth wants p.id
            && (match fst (List.nth tasks p.id) with
                | Breaker _ -> false
                (* They throw their flare instead. *)
                | Panel _ -> not (is_urgent p.id)
                | No_task -> true)
          and is_on (p : Game.player) = p.role = Zombie && p.pos = place in
          if List.exists is_dropper before.players
             && (not (List.exists is_on before.players))
             && not (Hashtbl.mem fallen place)
          then (
            incr drops;
            Hashtbl.add fallen place 4))
        shelves;
      game
      := Game.step
           before
           ~moves
           ~acts:(List.nth wants)
           ~panels:(List.nth wires)
           ~elapsed:(float !ticks);
      let was_blind =
        let until = Array.copy blind_until in
        fun id -> until.(id) >= !ticks
      in
      let was_closed =
        let until = Array.copy blind_until in
        fun id q -> is_closed ~at:(!ticks - 1) ~until:until.(id) q
      and was_fleeing =
        let until = Array.copy blind_until in
        fun id -> until.(id) - (!ticks - 1) > 15
      in
      let was_day q = were_open && is_day ~at:(!ticks - 1) q in
      let is_blind id = blind_until.(id) > !ticks in
      let was_lit = is_under_flare ~at:(!ticks - 1) in
      let has_flare_before = Array.copy has_flare in
      let throwers =
        List.filter
          (fun (p : Game.player) ->
            p.role = Human && List.nth wants p.id && has_flare.(p.id)
            && (if fst (List.nth tasks p.id) <> No_task
                then is_urgent p.id
                else
                  not
                    (List.exists
                       (fun place -> is_near place p && not (List.mem place fallen_before))
                       shelves))
            && Game.target_from before p.pos <> Null)
          before.players
      in
      let news =
        List.filter
          (fun (f : Game.flare) -> f.lights_at = !ticks - 1 + 3 && f.ends_at = f.lights_at + 10)
          !game.flares
      in
      (* Several can aim at the same thing. *)
      check "thrown" (List.length news <= List.length throwers && (news <> []) = (throwers <> []));
      List.iter
        (fun ({ target; lights_at; ends_at; _ } : Game.flare) ->
          incr thrown;
          check "onto something" (List.mem (Level.tile level target) [ Generator; Exit ]);
          check "of use" (if were_open then Level.tile level target = Exit else not (works target));
          check "only one" (not (List.exists (fun (other, _, _, until) -> other = target && until >= !ticks) !flares));
          check
            "close enough"
            (List.exists
               (fun (p : Game.player) ->
                 p.pos.z = target.z
                 && Float.hypot (float (p.pos.x - target.x)) (float (p.pos.y - target.y)) <= 7.)
               throwers);
          flares := (target, lit_by target, lights_at, ends_at) :: !flares)
        news;
      List.iter
        (fun (p : Game.player) ->
          let still = List.mem p.id !game.with_flare in
          let must_lose =
            Option.fold (find !game p.id) ~none:true ~some:(fun (p : Game.player) -> p.role = Zombie)
          in
          check "nobody gets a flare" (has_flare.(p.id) || not still);
          if must_lose then check "lost" (not still);
          if has_flare.(p.id) && (not must_lose) && not (List.memq p throwers) then check "kept" still;
          has_flare.(p.id) <- still)
        before.players;
      List.iter
        (fun (p : Game.player) ->
          let from = (Option.get (find before p.id)).pos in
          if p.role = Zombie
          then (
            if was_closed p.id p.pos
            then (
              check "only those who were there" (was_closed p.id from);
              let is_out q =
                List.mem (Level.tile level q) [ Empty; Shelf ]
                && not
                     (List.exists
                        (fun (_, cells, from, _) -> from < !ticks && !ticks <= from + 20 && List.mem q cells)
                        !flares)
              in
              let to_out = steps_to is_out in
              check
                "only towards the way out"
                (p.pos = from || to_out p.pos < to_out from || to_out from = max_int));
            if was_fleeing p.id
            then (
              check "a step" (abs (p.pos.x - from.x) + abs (p.pos.y - from.y) <= 1 && p.pos.z = from.z);
              if p.pos <> from then incr fled)
            else if was_blind p.id
            then (
              let asked = Option.map (Level.next_to from) (moves p.id) in
              check
                "as they want"
                (p.pos = from || was_day from || Option.map (Level.follow_stairs level) asked = Some p.pos);
              if p.pos <> from then incr wandered;
              if p.pos = from
                 && Option.fold asked ~none:false ~some:(fun q ->
                      was_closed p.id q && not (was_lit q))
              then incr shut_out)
            else (
              match moves p.id with
              | Some move when was_lit (Level.next_to from move) && p.pos = from -> incr kept_out
              | _ -> ());
            let is_caught =
              List.exists (fun (_, cells, from, _) -> from = !ticks && List.mem p.pos cells) !flares
            in
            if is_caught then blind_until.(p.id) <- !ticks + 20);
          check "blind" (Game.is_blind !game p.id = is_blind p.id))
        !game.players;
      views := look !game;
      let new_zombies =
        List.filter
          (fun (p : Game.player) ->
            p.role = Zombie && (Option.get (find before p.id)).role = Human)
          !game.players
      in
      let touches (h : Game.player) (z : Game.player) =
        let before = Option.get (find before z.id) in
        before.role = Zombie
        && (not (was_blind z.id))
        && (z.pos = h.pos
            (* On the staircase that the human has just taken. *)
            || (before.pos = z.pos && Level.follow_stairs level z.pos = h.pos)
            (* Or where a zombie walked onto one. *)
            || (before.pos.z <> z.pos.z && h.pos = { z.pos with z = before.pos.z })
            || (before.pos <> z.pos
                && abs (h.pos.x - before.pos.x) + abs (h.pos.y - before.pos.y) <= 1))
      in
      List.iter
        (fun (after : Game.player) ->
          let from = Option.get (find before after.id) in
          let dx = after.pos.x - from.pos.x
          and dy = after.pos.y - from.pos.y in
          if abs dx + abs dy > 1
          then (
            check "a lunge" (from.role = Zombie && List.nth wants after.id && not (was_blind after.id));
            check "in a line" ((dx = 0 && abs dy = 2) || (dy = 0 && abs dx = 2));
            let through =
              { from.pos with x = from.pos.x + (dx / 2); y = from.pos.y + (dy / 2) }
            in
            check "over nothing" (Level.walkable (Level.tile level through) && not (is_blocked through));
            check "rested" (ready.(after.id) <= !ticks);
            List.iter
              (fun (h : Game.player) ->
                if h.role = Human then check "nobody is left on the way" (h.pos <> through || was_day h.pos))
              !game.players;
            incr lunged;
            ready.(after.id) <- !ticks + 5)
          else if from.role <> after.role
          then ready.(after.id) <- !ticks + 5;
          let countdown = (View.status (Option.get (Game.view !game canvas after.id))).countdown in
          if after.role = Zombie
          then
            check
              "countdown"
              (countdown
               = if is_blind after.id
                 then blind_until.(after.id) - !ticks
                 else max 0 (ready.(after.id) - !ticks - 1)))
        !game.players;
      List.iter
        (fun h ->
          let count = List.length (List.filter (touches h) !game.players) in
          check "someone did it" (count > 0))
        new_zombies;
      List.iter
        (fun (z : Game.player) ->
          let certain =
            if was_blind z.id
            then 0
            else List.length (List.filter (fun (h : Game.player) -> h.pos = z.pos) new_zombies)
          and most = List.length (List.filter (fun h -> touches h z) new_zombies) in
          let all = (Game.result !game z.id).catches in
          let news = all - catches.(z.id) in
          let view = Option.get !views.(z.id) in
          check "they are told" ((View.status view).catches = all);
          let was_zombie = (Option.get (find before z.id)).role = Zombie in
          check "catches" (news <= most && (news >= certain || not was_zombie));
          check "newcomers catch nobody" (was_zombie || news = 0);
          check "nor do blind ones" (news = 0 || not (was_blind z.id));
          catches.(z.id) <- all)
        !game.players;
      List.iter
        (fun (p : Game.player) ->
          match (find before p.id, p.role) with
          | Some { role = Zombie; pos; _ }, _ when were_open ->
            let is_by_stairs = List.mem (Level.tile level p.pos) [ Stairs_up; Stairs_down ] in
            let to_dark = steps_to (fun q -> is_walkable q && not (was_day q)) in
            check
              "not into the light"
              (pos = p.pos || (not (was_day p.pos)) || is_by_stairs
               || (was_day pos && to_dark p.pos < to_dark pos));
            check
              "they don't stay in it"
              (p.pos <> pos
               || (not (was_day pos))
               || steps_to (fun q -> is_walkable q && not (was_day q)) pos = max_int
               || List.exists (fun q -> is_blocked q || was_closed p.id q) (pos :: sides pos));
            if pos = p.pos && moves p.id <> None && not (was_blind p.id) then incr refused
          | Some { role = Human; _ }, Zombie when were_open ->
            check "safe in the light" (not (was_day p.pos))
          | _ -> ())
        !game.players;
      List.iter
        (fun (p : Game.player) ->
          let has_moved =
            match (find !game p.id, moves p.id) with
            | Some after, _ -> after.pos <> p.pos
            | None, None -> false
            (* They got out: maybe by standing in the light, against a wall. *)
            | None, Some move ->
              let tile = Level.tile level (Level.next_to p.pos move) in
              tile = Exit || Level.walkable tile
          in
          if p.role = Human && has_moved then Hashtbl.replace left p.pos !ticks;
          (match find !game p.id with
           | Some after when after.pos.z <> p.pos.z ->
             (* By walking onto a staircase, not by standing on one. *)
             check "they walked" ((after.pos.x, after.pos.y) <> (p.pos.x, p.pos.y));
             check "to the other end" (Level.follow_stairs level after.pos = { after.pos with z = p.pos.z })
           | Some _ | None -> ());
          match find !game p.id with
          | Some { role = Human; pos; _ } when was_day pos ->
            in_light.(p.id) <- in_light.(p.id) + 1;
            check "only for a while" (in_light.(p.id) < 5)
          | None ->
            (* By the exit, or after a rest in its light. *)
            if in_light.(p.id) = 4 then incr rested
          | Some _ -> ())
        before.players;
      List.iter
        (fun (p : Game.player) ->
          if is_blocked p.pos
          then (
            incr climbed;
            check "zombies don't climb" (p.role = Human)))
        !game.players;
      List.iter
        (fun place ->
          let breakers =
            List.filter
              (fun (p : Game.player) ->
                p.role = Zombie && p.pos <> place && is_near place p && not (is_blind p.id))
              !game.players
          in
          if is_blocked place
          then (
            let left = max 0 (Hashtbl.find fallen place - min 3 (List.length breakers)) in
            if left = 0 then incr broken;
            Hashtbl.replace fallen place left))
        shelves;
      let humans = List.filter (fun (p : Game.player) -> p.role = Human) !game.players in
      let busy = Hashtbl.create 4 in
      (* Those with a breaker that is pulled, heard on their floor. *)
      let creaking = Hashtbl.create 4 in
      List.iter
        (fun place ->
          let is_at (cell, _) (p : Game.player) = p.role = Human && p.pos = cell in
          let was_working = works place in
          let lamps = lamps_of place in
          (* Between two generators, it is for the first. *)
          let sees (p : Game.player) =
            let near (g : Game.generator) =
              p.pos.z = g.place.z
              && abs (p.pos.x - g.place.x) + abs (p.pos.y - g.place.y) = 1
              && not (Repair.works g.repair)
            in
            match List.find_opt near (Iarray.to_list before.generators) with
            | Some first -> first.place = place
            | None -> false
          in
          if (not was_working) && not were_open
          then (
            (match config.repair with
             | `Breakers ->
               let there lamp = List.filter (fun p -> is_at lamp p && sees p) before.players in
               (* A breaker flips in the second tick, each being a second here, if any of those
                  who pull it are still there. *)
               let is_flipped ((cell, _) as lamp) =
                 let ids = List.map (fun (p : Game.player) -> p.id) (there lamp) in
                 let throws id = has_flare_before.(id) && is_urgent id in
                 let wanted = List.filter (fun id -> List.nth wants id && not (throws id)) ids in
                 match Hashtbl.find_opt pulled (place, cell) with
                 | Some by ->
                   Hashtbl.remove pulled (place, cell);
                   List.exists (fun id -> List.mem id ids) (by @ wanted)
                 | None ->
                   if wanted <> [] then Hashtbl.replace pulled (place, cell) wanted;
                   false
               in
               (* In the order they come around it: what is wrong depends on it. *)
               let order = [ (0, -1); (1, 0); (0, 1); (-1, 0) ] in
               List.iter
                 (fun (dx, dy) ->
                   let cell = { place with Level.x = place.Level.x + dx; y = place.y + dy } in
                   match List.find_opt (fun (other, _) -> other = cell) lamps with
                   (* Nothing can stop it once it works. *)
                   | Some lamp when (not (works place)) && is_flipped lamp ->
                     Hashtbl.replace creaking place ();
                     let now = lamps_of place in
                     let after = flip now cell in
                     if fewest 0 [ after ] < fewest 0 [ now ]
                     then incr right
                     else (
                       incr wrong;
                       let until = Option.value (Hashtbl.find_opt loud_until place) ~default:0 in
                       Hashtbl.replace loud_until place (max until (!ticks + 2)));
                     while Hashtbl.mem lamps_at place do Hashtbl.remove lamps_at place done;
                     List.iter (Hashtbl.add lamps_at place) (List.rev after)
                   | Some _ | None -> ();
                   if Hashtbl.mem pulled (place, cell) then Hashtbl.replace creaking place ())
                 order
             | `Wires ->
               List.iter
                 (fun ((cell, is_lit) as lamp) ->
                   let there = List.filter (fun p -> is_at lamp p && sees p) before.players in
                   List.iter
                     (fun (p : Game.player) ->
                       match fst (List.nth tasks p.id) with
                       | View.Panel panel ->
                         (match Hashtbl.find_opt seen (place, cell) with
                          | Some (_, now) -> check "as it was left" (panel = now)
                          | None -> Hashtbl.replace seen (place, cell) (panel, panel))
                       | _ -> check "it is there" is_lit)
                     there;
                   let turn (first, now) (p : Game.player) =
                     match List.nth wires p.id with
                     | Some panel when Panel.is_same now panel && not (Panel.is_solved now) -> (first, panel)
                     | _ -> (first, now)
                   in
                   Option.iter
                     (fun panel -> Hashtbl.replace seen (place, cell) (List.fold_left turn panel there))
                     (Hashtbl.find_opt seen (place, cell)))
                 lamps;
               let now =
                 List.map
                   (fun ((cell, is_lit) as lamp) ->
                     let turned (p : Game.player) =
                       match (fst (List.nth tasks p.id), List.nth wires p.id) with
                       | View.Panel wiring, Some panel when is_at lamp p && sees p ->
                         Some (Panel.is_same wiring panel && Panel.is_solved panel)
                       | _ -> None
                     in
                     let is_solved = List.exists Fun.id (List.filter_map turned before.players) in
                     if is_solved && not is_lit then incr solved;
                     (cell, is_lit || is_solved))
                   lamps
               in
               while Hashtbl.mem lamps_at place do Hashtbl.remove lamps_at place done;
               List.iter (Hashtbl.add lamps_at place) (List.rev now));
            List.iter
              (fun ((cell, is_lit) as lamp) ->
                match Hashtbl.find_opt seen (place, cell) with
                | Some (first, now)
                  when first <> now
                       && not (is_lit || works place || List.exists (is_at lamp) humans) ->
                  incr scrambled;
                  Hashtbl.remove seen (place, cell);
                  Hashtbl.replace loud_until place (!ticks + 3)
                | Some _ | None -> ())
              (lamps_of place);
            if works place
            then Hashtbl.replace loud_until place (!ticks + 3)
            else if List.exists
                      (fun ((_, is_lit) as lamp) ->
                        (config.repair = `Breakers || not is_lit) && List.exists (is_at lamp) humans)
                      (lamps_of place)
            then Hashtbl.replace busy place ()))
        generators;
      let repaired = List.length (List.filter works generators) in
      check "needed" (!game.still_needed = max 0 (min 4 (List.length generators) - repaired));
      if !game.still_needed = 0 && not were_open then (
        incr opened;
        opened_at := !ticks);
      if List.length !game.escaped > List.length before.escaped
      then (
        incr escaped;
        check "only by an open exit" were_open);
      List.iter
        (fun (p : Game.player) ->
          let same = List.filter (fun (q : Game.player) -> q.id = p.id) !game.players in
          check "inside once" (List.length same = 1 && not (List.mem p.id !game.escaped));
          let view = Option.get !views.(p.id) in
          let status = View.status view in
          let is_open = !game.still_needed = 0 in
          View.iter view ~f:(fun ~x ~y tile ->
            let q = { p.pos with x = p.pos.x + x; y = p.pos.y + y } in
            let is_lit = is_open && Level.tile level q = Empty && is_day ~at:!ticks q in
            let is_flared =
              Level.tile level q = Empty && is_closed ~at:!ticks ~until:blind_until.(p.id) q
            and is_fused = Level.tile level q = Empty && is_near_fuse ~at:!ticks q in
            match tile with
            | Flare_light -> check "flare" (is_flared && not is_lit)
            | Fuse_light -> check "fuse" (is_fused && not (is_flared || is_lit))
            | Zombie | Blind_zombie ->
              let zombies =
                List.filter
                  (fun (z : Game.player) -> z.role = Zombie && z.pos = q)
                  !game.players
              in
              check
                "who is blind"
                (List.exists
                   (fun (z : Game.player) -> is_blind z.id = (tile = Blind_zombie))
                   zombies)
            | Daylight ->
              incr lit;
              if Hashtbl.find depths q > 2 then incr spread;
              check "light" is_lit
            | Shelf ->
              check "standing" (List.mem q shelves && not (Hashtbl.mem fallen q))
            | Barricade { planks } -> check "planks" (((3 * Hashtbl.find fallen q) + 3) / 4 = planks)
            | Tracks { freshness } ->
              incr tracked;
              let age = !ticks - Hashtbl.find left q in
              check "for zombies" (p.role = Zombie && Level.tile level q = Empty
                 && not (is_lit || is_flared || is_fused));
              check "fresh" (age < 3 && freshness = 3 - age)
            | Floor ->
              check "dark" (not (is_lit || is_flared || is_fused));
              check
                "no tracks"
                (p.role = Human
                 || Level.tile level q <> Empty
                 || !ticks - Option.value (Hashtbl.find_opt left q) ~default:(-3) >= 3);
              check "broken" (Level.tile level q = Empty || Hashtbl.find fallen q = 0)
            | _ -> ());
          let distance (q : Level.pos) =
            Float.hypot (float (q.x - p.pos.x)) (float (q.y - p.pos.y))
          in
          let closest =
            List.fold_left
              (fun closest (q : Game.player) ->
                if q.role = Zombie && q.pos.z = p.pos.z && not (is_blind q.id)
                then Float.min closest (distance q.pos)
                else closest)
              infinity
              !game.players
          in
          let danger =
            if p.role = Zombie || closest > 8. || (is_open && is_day ~at:!ticks p.pos)
            then 0
            else if closest > 5.
            then 1
            else if closest > 3.
            then 2
            else 3
          in
          check "danger" (status.danger = danger);
          (match Game.target_from !game p.pos with
           | This target when p.role = Human ->
             let is_there = ref false in
             View.iter view ~f:(fun ~x ~y tile ->
               match tile with
               | (Generator _ | Exit_open)
                 when { p.pos with x = p.pos.x + x; y = p.pos.y + y } = target -> is_there := true
               | _ -> ());
             check "it is in sight" !is_there
           | This _ | Null -> ());
          check
            "its flare"
            ((if status.flare = Urgent then View.In_range else status.flare)
             = if not has_flare.(p.id)
               then No_flare
               else if Game.target_from !game p.pos = Null
               then Kept
               else In_range);
          let threats =
            List.filter
              (fun (q : Game.player) ->
                q.role = Zombie && (not (is_blind q.id)) && q.pos.z = p.pos.z
                && 2. *. distance q.pos <= float (config.human_view_radius + 1))
              !game.players
          in
          if status.flare = Urgent then check "a zombie is there" (threats <> []);
          if status.flare = In_range
          then check "none is beside them" (List.for_all (fun (q : Game.player) -> distance q.pos > 1.) threats);
          if danger > 0 then incr beats;
          check "time" (status.seconds_left = config.time_limit - !ticks);
          let steps (q : Level.pos) = max (abs (q.x - p.pos.x)) (abs (q.y - p.pos.y)) in
          let is_loud (place : Level.pos) =
            match Hashtbl.find_opt loud_until place with
            | Some tick when !ticks < tick -> true
            | Some _ | None ->
              place.z = p.pos.z
              && (Hashtbl.mem creaking place || (Hashtbl.mem busy place && steps place <= 7))
          in
          match p.role with
          | Human -> check "nobody tells humans" (status.noise = None)
          | Zombie ->
            if check_noise level p.pos (List.filter is_loud generators) status.noise
            then incr heard)
        !game.players;
      check "someone to watch" (Game.is_over !game || Game.to_watch !game <> None)
    done;
    let results = List.init 9 (Game.result !game) in
    let count fate =
      List.length (List.filter (fun (r : Game.result) -> r.fate = fate) results)
    in
    List.iter
      (fun (r : Game.result) ->
        check
          "everyone is counted"
          (count First_zombie = 1
           && r.escaped = count Escaped
           && r.infected = count Infected
           && r.left_behind = count Left_behind
           && r.first_zombies = count First_zombie))
      results
  done;
  check
    (Printf.sprintf
       "all was explored: %d %d %d %d %d %d %d %d %d %d %d %d %d %d"
       !thrown
       !wandered
       !kept_out
       !opened
       !escaped
       !heard
       !beats
       !refused
       !lit
       !drops
       !climbed
       !broken
       !tracked
       !rested)
    (List.for_all (fun count -> !count > 50) [ opened; escaped; refused; drops; climbed; lunged; thrown; wandered; fled; spread ]
     && !shut_out > 0
     && !broken > 0
     && !kept_out > 5
     && !rested > 5
     && !right > 50
     && !wrong > 50
     && !solved > 50
     && !scrambled > 50
     && !tracked > 1000
     && List.for_all (fun count -> !count > 1000) [ heard; beats; lit ])
;;

(* Random walks through the lifecycle, checked against what each state promises. *)
let test_lifecycle () =
  let abandoned = ref 0
  and rounds = ref 0
  and left_out = ref 0
  and hurried = ref 0
  and turns = ref 0
  and pairs = ref 0 in
  for _ = 1 to 3000 do
    let is_large = int 8 = 0 in
    (* The smallest map: they take the longest to make, and don't matter here. *)
    let config =
      { default with
        width = 8;
        height = 8;
        number_of_floor = 1;
        map = `Open;
        max_player_count = (if is_large then 12 + int 2 else 2 + int 3);
        time_limit = 6
      }
    in
    let seats = config.max_player_count in
    let players = Lifecycle.players in
    let check_state (type state) (t : state Lifecycle.t) =
      let here = players t in
      let count = List.length here in
      check "no duplicates" (List.length (List.sort_uniq compare here) = count);
      check "seats" (count <= seats);
      match t.phase with
      | Lobby { ready; resting } ->
        check "who is there" (List.sort compare here = List.sort compare (ready @ resting));
        let is_enough =
          if t.round = 0 then ready <> [] && count >= 2 else List.length ready >= 2
        in
        check "waits for something" (resting <> [] || not is_enough);
        check "nobody hurries whoever comes second" (t.round > 0 || count > 1 || ready = []);
        check "a free seat, at first" (t.round > 0 || count < seats);
        check "abandoned when empty" (count > 0 || t.round = 0);
        check "full" (Lifecycle.is_full t = (count = seats));
        check "can start" (Lifecycle.can_start t = is_enough)
      | Running { game; here } ->
        check "someone is there" (count > 0);
        check
          "who is inside is there"
          (List.for_all (fun (p : Game.player) -> List.mem p.id here) game.players)
    in
    (* [last] is who was the first zombie of the last game. *)
    let rec go : type state. state Lifecycle.t -> last:int list -> int -> unit =
      fun t ~last steps ->
      check_state t;
      if steps > 0
      then (
        let id = int (if is_large then 14 else 6) in
        let continue : type state. state Lifecycle.next -> unit = function
          | Stay next ->
            check "same round" (next.round = t.round);
            go next ~last (steps - 1)
          | Start ({ phase = Running { game; here }; _ } as next) ->
            incr rounds;
            check "next round" (next.round = t.round + 1);
            check "starts" (List.length here >= 2 && List.length game.players = List.length here);
            let first = game.first_zombies in
            let count = if List.length here < 12 then 1 else 2 in
            check "how many" (List.length first = count);
            if count = 2 then incr pairs;
            check "each once" (List.length (List.sort_uniq compare first) = count);
            (* Nobody gets a second turn before everyone had their first. *)
            let waiting = List.filter (fun id -> not (List.mem id t.were_first)) here in
            let is_waiting id = List.mem id waiting in
            check
              "in turn"
              (List.for_all is_waiting first
               || List.for_all (fun id -> List.mem id first) waiting);
            check "others" (List.for_all (fun id -> is_waiting id || not (List.mem id last)) first);
            if waiting = [] then incr turns;
            go next ~last:game.first_zombies (steps - 1)
          | End (game, ({ phase = Lobby { ready; resting; _ }; _ } as next)) ->
            check "over, or everyone left" (Game.is_over game);
            check "all rest" (ready = [] && resting <> []);
            check "rounds go on" (next.round = t.round);
            go next ~last (steps - 1)
          | Abandon -> incr abandoned
        in
        match (int 8, t.phase) with
        | (0 | 1), Lobby _ ->
          let next = Lifecycle.join ~rng t id in
          (match next with
           | Stay next ->
             check "joined" (List.mem id (players next) || Lifecycle.is_full t)
           | Start next ->
             check "joined and started" (List.mem id (players next));
             check "with everyone" (List.length (players next) = 1 + List.length (players t))
           | Abandon -> failwith "abandoned by joining");
          continue next
        | 2, _ ->
          let next = Lifecycle.leave ~rng t id in
          (match next with
           | Stay next -> check "left" (not (List.mem id (players next)))
           | Start next -> check "left, and started" (not (List.mem id (players next)))
           | End (_, next) -> check "left, and ended" (not (List.mem id (players next)))
           | Abandon -> check "the last one" (players t = [ id ] || players t = []));
          continue next
        | 3, Lobby _ when int 20 = 0 ->
          let next = Lifecycle.expire t in
          check "expires" ((next = Abandon) = (players t = [] || t.round > 0));
          continue next
        | 3, Lobby { ready; _ } when int 3 = 0 ->
          let next = Lifecycle.stop_waiting ~rng t in
          (match next with
           | Start next ->
             let chosen =
               if t.round = 0
               then players t
               else (
                 incr left_out;
                 ready)
             in
             if t.round = 0 then incr hurried;
             check "only those" (List.sort compare (players next) = List.sort compare chosen)
           | Stay _ -> check "too few" (not (Lifecycle.can_start t))
           | Abandon -> failwith "abandoned by starting");
          continue next
        | _, Lobby { ready; resting; _ } ->
          let next = Lifecycle.get_ready ~rng t id in
          (match next with
           | Stay { phase = Lobby lobby; _ } ->
             let is_ready = List.mem id lobby.ready in
             let is_alone = t.round = 0 && List.length (players t) < 2 in
             check "ready"
               (is_ready = ((not is_alone) && (List.mem id ready || List.mem id resting)))
           | Start _ -> check "the last to be ready" (resting = [ id ])
           | Abandon -> failwith "abandoned by playing");
          continue next
        | _, Running _ ->
          let moves _ = Some (List.nth [ `Up; `Down; `Left; `Right ] (int 4)) in
          let elapsed = float (int 8) in
          continue (Lifecycle.tick t ~moves ~acts:(fun _ -> int 2 = 0) ~panels:(fun _ -> None) ~elapsed))
    in
    go (Lifecycle.create (rules config)) ~last:[] 100
  done;
  check
    (Printf.sprintf "explored: %d %d %d %d %d %d" !abandoned !rounds !left_out !hurried !turns !pairs)
    (List.for_all (fun count -> !count > 100) [ abandoned; rounds; left_out; hurried; turns ])
;;

let test_protocol () =
  let view =
    let practice = Practice.start ~rng (rules open_field) in
    match Practice.now practice with
    | Update view -> view
    | Waiting _ | Game_over _ -> failwith "it starts at once"
  in
  let open Protocol in
  let same phase event =
    check "decoded as encoded" (decode phase (encode event) = Ok event)
  in
  let result =
    { Game.fate = Escaped; escaped = 0; infected = 999; left_behind = 256; first_zombies = 2; catches = 3 }
  in
  let waiting =
    { Waiting.here = 1000; seats = 1001; ready = 999; is_ready = true; starts_in = Some 0 }
  in
  let unhurried = { waiting with is_ready = false; starts_in = None } in
  let standing =
    { Standing.result; round = 2; points = 5; best = 700; next = waiting }
  in
  same Joining (Joined 7);
  same Joining (Rejected "Game not found!");
  same Joining (Rejected "");
  same Playing (Update view);
  List.iter
    (fun fate ->
      let result = { result with fate } in
      same Playing (Game_over { standing with result });
      same Playing (Game_over { standing with result; next = unhurried }))
    [ Escaped; Infected; Left_behind; First_zombie ];
  let refused phase message = check message (Result.is_error (decode phase message)) in
  same Playing (Waiting waiting);
  same Playing (Waiting unhurried);
  refused Joining (encode (Waiting waiting));
  refused Playing (encode (Waiting waiting) ^ "\000");
  refused Playing "Wx\000\000\000\000\000\000\000\000";
  refused Joining (encode (Update view));
  let over = encode (Game_over standing) in
  refused Joining over;
  refused Playing (over ^ "\000");
  refused Playing "GEx\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000";
  refused Playing (encode (Joined 7));
  refused Playing (encode (Rejected "no"));
  List.iter (refused Joining) [ ""; "J"; "Jx"; "?" ];
  List.iter (refused Playing) [ ""; "U"; "U\000\001"; "U\000\001\001\007"; "G"; "GX"; "?" ];
  List.iter
    (fun command ->
      check "command" (decode_command (encode_command command) = Some command))
    [ Move `Up; Move `Down; Move `Left; Move `Right; Act; Ready; Quit ];
  List.iter (fun text -> check "not a command" (decode_command text = None)) [ ""; "x"; "uu" ];
  (* Random bytes never raise. *)
  for _ = 1 to 20_000 do
    let message =
      String.init (int 24) (fun i -> if i = 0 then "JRUGW".[int 5] else Char.chr (int 17))
    in
    ignore (decode Joining message);
    match decode Playing message with
    | Ok (Update view) -> View.iter view ~f:(fun ~x:_ ~y:_ _ -> ())
    | Ok (Waiting _ | Game_over _) | Error _ -> ()
  done
;;

(* Drives a scheduler, and checks after every event what must always hold, against a
   simple model of what the workers were told and have reported. *)
let test_scheduler () =
  let load = 10 in
  let rules =
    rules { Config.default_game_config with max_player_count = 1; tick_delta = 0.1 }
  in
  let scheduler = ref (Scheduler.create ~workers:3 ~enough:30 ~max_games:12) in
  let ask event =
    let #(answer, next, actions) = Scheduler.handle !scheduler event in
    scheduler := next;
    (answer, actions)
  in
  let tell event =
    let (), actions = ask event in
    actions
  in
  let create () =
    let #(answer, next, actions) = Scheduler.handle !scheduler (Create_game rules) in
    scheduler := next;
    match answer with
    | Null -> (None, actions)
    | This game -> (Some game, actions)
  in
  let host game = Worker.Host { game; rules } in
  let ended game = Worker.Game { game; status = Ended } in
  check "load" (Rules.load rules = load);
  (* Workers are filled one after the other. *)
  check "first" (create () = (Some 0, [ Start 0; Tell (0, host 0) ]));
  check "second" (create () = (Some 1, [ Tell (0, host 1) ]));
  check "third" (create () = (Some 2, [ Tell (0, host 2) ]));
  check "fourth" (create () = (Some 3, [ Start 1; Tell (1, host 3) ]));
  check "room again" (tell (Report (0, ended 1)) = [] && create () = (Some 4, [ Tell (0, host 4) ]));
  check "unknown" (fst (ask (Join 1)) = Error No_such_game);
  check "known" (fst (ask (Join 3)) = Ok 1);
  let listed game =
    let #(lobbies, _, _) = Scheduler.handle !scheduler List_lobbies in
    List.exists (fun (lobby : Game_t.lobby_info) -> lobby.game_id = game) lobbies
  in
  let waiting players = tell (Report (1, Game { game = 3; status = Waiting { players } })) in
  check "listed" (listed 3);
  check "full" (waiting 1 = [] && not (listed 3));
  check "a free seat" (waiting 0 = [] && listed 3);
  check "started" (tell (Report (1, Game { game = 3; status = Started })) = []);
  check "too late" (fst (ask (Join 3)) = Error Already_started && not (listed 3));
  check "between two games" (waiting 0 = [] && fst (ask (Join 3)) = Ok 1);
  check "started again" (tell (Report (1, Game { game = 3; status = Started })) = []);
  (* One that can't keep up gets no more games until it can. *)
  check "ended" (tell (Report (0, ended 4)) = []);
  check "strained" (tell (Report (0, Health Strained)) = []);
  check "avoided" (create () = (Some 5, [ Tell (1, host 5) ]));
  check "fine" (tell (Report (0, Health Fine)) = []);
  check "used again" (create () = (Some 6, [ Tell (0, host 6) ]));
  (* An idle worker stops, unless a game is on its way. *)
  check "not idle" (tell (Report (1, Idle)) = []);
  check "last games" (tell (Report (1, ended 3)) @ tell (Report (1, ended 5)) = []);
  check "stops" (tell (Report (1, Idle)) = [ Tell (1, Stop) ]);
  check "passed over" (create () = (Some 7, [ Start 2; Tell (2, host 7) ]));
  check "stopped" (tell (Exited (1, Finished)) = []);
  (* A crash takes its games with it. *)
  check "crash" (tell (Exited (2, Crashed)) = [ Discard_orders 2 ]);
  check "lost" (fst (ask (Join 7)) = Error No_such_game);
  check "reported too late" (tell (Report (2, ended 7)) = []);
  (* So does one that hasn't read yet that it must stop: the next mustn't obey for it. *)
  check "last game" (tell (Report (0, ended 0)) @ tell (Report (0, ended 2)) @ tell (Report (0, ended 6)) = []);
  check "stops too" (tell (Report (0, Idle)) = [ Tell (0, Stop) ]);
  check "crash while stopping" (tell (Exited (0, Crashed)) = [ Discard_orders 0 ]);
  (* Anything, in any order. *)
  let started = Array.make 3 false
  and hosted = Array.make 3 []
  and orders = Array.init 3 (fun _ -> Queue.create ()) in
  let scheduler = ref (Scheduler.create ~workers:3 ~enough:30 ~max_games:12) in
  let restarts = ref 0
  and given_up = ref 0 in
  let act = function
    | Scheduler.Start id ->
      check "started once" (not started.(id));
      incr restarts;
      started.(id) <- true
    | Tell (id, order) -> Queue.add order orders.(id)
    | Discard_orders id -> Queue.clear orders.(id)
  in
  let tell event =
    let #((), next, actions) = Scheduler.handle !scheduler event in
    scheduler := next;
    List.iter act actions
  in
  let exit id ending =
    started.(id) <- false;
    hosted.(id) <- [];
    tell (Exited (id, ending))
  in
  let obey id : Worker.control -> unit = function
    | Host { game; _ } -> hosted.(id) <- (game, ref 0) :: hosted.(id)
    | Give_up { game } ->
      (match List.assoc_opt game hosted.(id) with
       | Some { contents = 0 } ->
         incr given_up;
         hosted.(id) <- List.remove_assoc game hosted.(id);
         tell (Report (id, ended game))
       | Some players ->
         tell (Report (id, Game { game; status = Waiting { players = !players } }))
       | None -> ())
    | Stop ->
      check "stops without games" (hosted.(id) = []);
      exit id Finished
  in
  for _ = 1 to 100_000 do
    let id = int 3 in
    (match int 10 with
     | 0 | 1 | 2 ->
       let #(answer, next, actions) = Scheduler.handle !scheduler (Create_game rules) in
       scheduler := next;
       List.iter act actions;
       (match answer with
        | This _ -> ()
        | Null -> check "refused for a reason" (actions = []))
     | (3 | 4 | 5) when started.(id) -> Option.iter (obey id) (Queue.take_opt orders.(id))
     | (6 | 7) when hosted.(id) <> [] ->
       let game, players = List.nth hosted.(id) (int (List.length hosted.(id))) in
       if int 3 = 0
       then (
         players := int 2;
         tell (Report (id, Game { game; status = Waiting { players = !players } })))
       else (
         hosted.(id) <- List.remove_assoc game hosted.(id);
         tell (Report (id, ended game)))
     | 8 when started.(id) && hosted.(id) = [] -> tell (Report (id, Idle))
     | 9 when started.(id) && int 50 = 0 -> exit id Crashed
     | 9 when started.(id) ->
       tell (Report (id, Health (if int 2 = 0 then Strained else Fine)))
     | _ -> ());
    Array.iteri
      (fun id orders ->
        check "nothing waits for a stopped worker" (started.(id) || Queue.is_empty orders))
      orders
  done;
  (* When all is done, nothing must be left. *)
  while Array.exists (fun orders -> not (Queue.is_empty orders)) orders do
    Array.iteri
      (fun id orders -> if started.(id) then Option.iter (obey id) (Queue.take_opt orders))
      orders
  done;
  Array.iteri
    (fun id games -> List.iter (fun (game, _) -> tell (Report (id, ended game))) games)
    hosted;
  let #(lobbies, _, _) = Scheduler.handle !scheduler List_lobbies in
  check "no lobby is left" (lobbies = []);
  check "all was explored" (!restarts > 100 && !given_up > 100)
;;

(* The list that clients read from the repository. *)
let test_servers () =
  let file = Filename.concat (Filename.dirname Sys.executable_name) "../servers.json" in
  let published = In_channel.(with_open_bin file input_all) in
  let list = Servers_j.server_list_of_string published in
  check "published server" (Discovery.choose list = Ok Config.default_server_url);
  List.iter
    (fun ({ url; _ } : Servers_t.server) ->
      check "a server is given in full" (String.starts_with ~prefix:"https://" url);
      check "a server is given as used" (Config.given_server_url (Some url) = Some url))
    list.servers;
  let refused what list = check what (Result.is_error (Discovery.choose list)) in
  refused "old client" { list with protocol = Protocol.version + 1 };
  refused "old server" { list with protocol = Protocol.version - 1 };
  refused "no server" { list with servers = [] };
  (* Things can be added to the list without troubling the clients that are out there. *)
  let more = {|{"news":"hi","protocol":2,"servers":[{"name":"a","url":"b","region":"eu"}]}|} in
  check
    "unknown fields"
    ((Servers_j.server_list_of_string more).servers = [ { Servers_t.name = "a"; url = "b" } ])
;;

let test_usable_cores () =
  let v1 = "/sys/fs/cgroup/cpu/cpu.cfs_" in
  let usable files = Config.usable_cores ~read:(fun file -> List.assoc_opt file files) ~cores:8 in
  let v2 text = usable [ ("/sys/fs/cgroup/cpu.max", text) ] in
  let v1 quota = usable [ (v1 ^ "quota_us", quota); (v1 ^ "period_us", "100000\n") ] in
  check "no limit known" (usable [] = 8);
  check "no limit" (v2 "max 100000\n" = 8 && v1 "-1\n" = 8);
  List.iter
    (fun (quota, cores) ->
      check ("limit of " ^ quota) (v2 (quota ^ " 100000\n") = cores && v1 (quota ^ "\n") = cores))
    [ ("1", 1); ("10000", 1); ("100000", 1); ("100001", 2); ("250000", 3); ("9900000", 8) ];
  check "nonsense" (List.for_all (fun text -> v2 text = 8) [ ""; "1"; "a b"; "0 0"; "5 0"; "1 2 3" ])
;;

let contains text part =
  let length = String.length part in
  let rec from i =
    i + length <= String.length text && (String.sub text i length = part || from (i + 1))
  in
  from 0
;;

(* What players read between two games, for any end of a game. *)
let test_recap () =
  for _ = 1 to 20_000 do
    let fate = [| Game.Escaped; Infected; Left_behind; First_zombie |].(int 4) in
    let some is_theirs = int 4 + if is_theirs then 1 else 0 in
    let result : Game.result =
      { fate;
        escaped = some (fate = Escaped);
        infected = some (fate = Infected);
        left_behind = some (fate = Left_behind);
        first_zombies = some (fate = First_zombie);
        catches = (if fate = Escaped || fate = Left_behind then 0 else int 3)
      }
    in
    let points = Game.points result + int 5 in
    let next : Waiting.t =
      { here = 1; seats = 4; ready = 0; is_ready = false; starts_in = None }
    in
    let standing : Standing.t =
      { result; round = 1 + int 3; points; best = points + int 3; next }
    in
    let groups = Recap.groups standing in
    let sum = List.fold_left (fun sum { Recap.count; _ } -> sum + count) 0 in
    check
      "everyone is somewhere"
      (sum groups
       = result.escaped + result.infected + result.left_behind + result.first_zombies);
    check "only those who are" (List.for_all (fun { Recap.count; _ } -> count > 0) groups);
    check "out" (sum (List.filter (fun { Recap.is_out; _ } -> is_out) groups) = result.escaped);
    check
      "zombies"
      (sum (List.filter (fun { Recap.role; _ } -> role = Zombie) groups)
       = result.infected + result.first_zombies);
    let yours = List.filter (fun { Recap.is_yours; _ } -> is_yours) groups in
    check "the player is in one" (List.length yours = 1);
    check
      "good news"
      (Recap.is_won standing
       = if fate = First_zombie || fate = Infected
         then result.escaped = 0
         else List.for_all (fun { Recap.is_out; _ } -> is_out) yours);
    check
      "all the same end"
      ((Recap.title standing = "Zombies win!")
       = (result.escaped = 0 && (fate = First_zombie || fate = Infected)));
    check
      "caught, and nothing else"
      ((Recap.title standing = "They got you!") = 
         (fate = Infected && result.catches = 0 && result.escaped > 0));
    let gained = Game.points result
    and gain = Recap.gain standing in
    check "gained" (String.starts_with gain ~prefix:(Printf.sprintf "+%d: " gained));
    check "what for" (contains gain "caught" = (fate = Infected || fate = First_zombie));
    check "or why not" ((gained = 0) = (contains gain "nobody" || contains gain "never"));
    match Recap.total standing with
    | None ->
      check "nothing to add" (standing.best = 0 || (standing.round = 1 && points = standing.best))
    | Some text ->
      check "their points" (contains text (string_of_int points));
      check "and the best" (contains text (string_of_int standing.best) || points = standing.best);
      check "who leads" (contains text "the most!" = (points = standing.best))
  done
;;

let test_waiting () =
  for _ = 1 to 20_000 do
    let seats = 2 + int 11 in
    let here = 1 + int seats in
    let ready = int (here + 1) in
    let is_ready = ready > 0 && int 2 = 0 in
    let starts_in = if ready > 0 && int 2 = 0 then Some (int 21) else None in
    let waiting : Waiting.t = { here; seats; ready; is_ready; starts_in } in
    check "can ask" (Waiting.can_ask waiting = (here > 1 && not is_ready));
    let waited = int 30 in
    let left = Waiting.seconds_left waiting ~waited in
    check "known at first" (Waiting.seconds_left waiting ~waited:0 = starts_in);
    (match (left, Waiting.seconds_left waiting ~waited:(waited + 1)) with
     | Some left, Some later -> check "counts down" (later = Int.max 0 (left - 1) && left >= 0)
     | None, None -> ()
     | _ -> failwith "forgets when it starts");
    let first = Waiting.first_game waiting ~waited
    and next = Waiting.next_game waiting ~waited in
    let count text = contains text (Printf.sprintf "%d of " ready) in
    (match left with
     | Some left ->
       check "when" (contains first (Printf.sprintf " %d s" left));
       check "when, afterwards" (here = 1 || contains next (Printf.sprintf " %d s" left))
     | None ->
       check "no time" (not (contains first " s" || contains next " s"));
       (* Or else they don't know that it only depends on the others. *)
       check "what is missing" (count first || here = 1 || not is_ready));
    check "how many are ready" (here = 1 || count next)
  done;
  let nobody : Waiting.t =
    { here = 0; seats = 1; ready = 0; is_ready = false; starts_in = None }
  in
  check "practice" (contains (Waiting.next_game nobody ~waited:0) "practice")
;;

let () =
  (* The longest first, so that nothing waits for them at the end. *)
  Parallel.run
    "core"
    [ ("objectives", test_objectives);
      ("variety", test_variety);
      ("ways", test_ways);
      ("places", test_places);
      ("lifecycle", test_lifecycle);
      ("levels", test_levels);
      ("scheduler", test_scheduler);
      ("recap", test_recap);
      ("waiting", test_waiting);
      ("usable_cores", test_usable_cores);
      ("servers", test_servers);
      ("rules", test_rules);
      ("get", test_get);
      ("views", test_views);
      ("windows", test_windows);
      ("largest_view", test_largest_view);
      ("game", test_game);
      ("escape", test_escape);
      ("sides", test_sides);
      ("panels", test_panels);
      ("board", test_board);
      ("repeats", test_repeats);
      ("breakers", test_breakers);
      ("half_done", test_half_done);
      ("lesson", test_lesson);
      ("stairs", test_stairs);
      ("barricades", test_barricades);
      ("lunges", test_lunges);
      ("daylight", test_daylight);
      ("flares", test_flares);
      ("arrows", test_arrows);
      ("ties", test_ties);
      ("seed", test_seed);
      ("scent", test_scent);
      ("symmetry", test_symmetry);
      ("steps", test_steps);
      ("protocol", test_protocol)
    ]
;;
