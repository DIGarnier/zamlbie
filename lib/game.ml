(** The rules of a running game, with neither I/O nor clocks: a [t] is an immutable
    value and every function here returns a new one. *)

type role =
  | Human
  | Zombie

type move =
  [ `Up
  | `Down
  | `Left
  | `Right
  ]

type player =
  { id : int;
    role : role;
    pos : Level.pos
  }

(** What became of a player, once the game is over. *)
type fate =
  | Escaped
  | Infected
  | Left_behind  (** Still inside when the time was up. *)
  | First_zombie  (** They had nothing to escape from. *)

(** Everyone wins or loses for themselves. The counts leave out those who quit, unless they
    had escaped. *)
type result =
  { fate : fate;
    escaped : int;
    infected : int;
    left_behind : int;
    catches : int  (** How many humans this player infected. *)
  }

type generator =
  { place : Level.pos;
    work : int;  (** Done so far. It is repaired at [Rules.repair_work]. *)
    is_busy : bool;  (** Someone is repairing it. *)
    loud_for : int  (** The ticks during which it is still heard, after it was repaired. *)
  }

type shelf_state =
  | Standing
  | Fallen of { work : int }  (** What it still takes zombies to break it. *)
  | Broken

type shelf =
  { shelf_place : Level.pos;
    state : shelf_state
  }

open struct
  module Pos_set = Set.Make (struct
      type t = Level.pos

      let compare = compare
    end)

  (* From a cell to another. *)
  module Way_set = Set.Make (struct
      type t = Level.pos * Level.pos

      let compare = compare
    end)

  (* Exits, once open, are for humans only. *)
  let move level ~exits_are_open player (move : move) =
    let pos = player.pos in
    let moved =
      match move with
      | `Up -> { pos with y = pos.y - 1 }
      | `Down -> { pos with y = pos.y + 1 }
      | `Left -> { pos with x = pos.x - 1 }
      | `Right -> { pos with x = pos.x + 1 }
    in
    let tile = Level.tile level moved in
    if Level.walkable tile || (tile = Exit && exits_are_open && player.role = Human)
    then moved
    else pos
  ;;

  let is_next_to (a : Level.pos) (b : Level.pos) =
    a.z = b.z && abs (a.x - b.x) + abs (a.y - b.y) = 1
  ;;

  (* More get in each other's way, to repair as well as to break. *)
  let max_repairers = 3
end

include (struct
  type t =
    { rules : Rules.t;
      level : Level.t;
      players : player list;
      first_zombies : int list;
      escaped : int list;
      catchers : int list;
      generators : generator iarray;
      shelves : shelf iarray;
      exits : Level.pos iarray;
      from_exits : Level.distances;
      stairs_up : Level.pos iarray;
      stairs_down : Level.pos iarray;
      repair_work : int;
      barricade_work : int;
      still_needed : int;
      elapsed : float
    }

  let make_unsafe rules level players =
    let generators =
      Iarray.map
        (fun place -> { place; work = 0; is_busy = false; loud_for = 0 })
        (Level.find_all level Generator)
    in
    let is_zombie player = player.role = Zombie in
    let exits = Level.find_all level Exit in
    { rules;
      level;
      players;
      first_zombies = List.map (fun player -> player.id) (List.filter is_zombie players);
      escaped = [];
      catchers = [];
      generators;
      shelves =
        Iarray.map
          (fun shelf_place -> { shelf_place; state = Standing })
          (Level.find_all level Shelf);
      exits;
      from_exits = Level.distances level (Iarray.to_list exits) ~up_to:Rules.daylight;
      stairs_up = Level.find_all level Stairs_up;
      stairs_down = Level.find_all level Stairs_down;
      repair_work = Rules.repair_work rules;
      barricade_work = Rules.barricade_work rules;
      still_needed = Int.min (Rules.generators_needed rules) (Iarray.length generators);
      elapsed = 0.
    }
  ;;

  (* The best place for the zombie among those that are left: not next to a human. *)
  let far_from humans places =
    let distance (a : Level.pos) (b : Level.pos) = abs (a.x - b.x) + abs (a.y - b.y) in
    let nearest place =
      List.fold_left
        (fun nearest human -> Int.min nearest (distance place human))
        max_int
        humans
    in
    List.fold_left
      (fun best place -> if nearest place > nearest best then place else best)
      (List.hd places)
      places
  ;;

  let start ?(first_zombies = []) ~rng rules ids =
    let rules = Rules.for_players rules (List.length ids) in
    let candidates = List.filter (fun id -> List.mem id ids) first_zombies in
    let candidates = if candidates = [] then ids else candidates in
    let level = Building.generate ~rng rules in
    let count = List.length ids in
    (* Someone who plays alone is there to practise. *)
    let zombies =
      if count < 2
      then []
      else [ List.nth candidates (Random.State.int rng (List.length candidates)) ]
    in
    let humans = List.filter (fun id -> not (List.mem id zombies)) ids in
    (* The rules guarantee a spawn per player. The zombie gets a choice. *)
    let spawns = Level.spawns ~rng level (count + 8) in
    let taken = List.filteri (fun i _ -> i < List.length humans) spawns
    and others = List.filteri (fun i _ -> i >= List.length humans) spawns in
    make_unsafe
      rules
      level
      (List.map2 (fun id pos -> { id; role = Human; pos }) humans taken
       @ List.map (fun id -> { id; role = Zombie; pos = far_from taken others }) zombies)
  ;;

  let remove_player t id =
    { t with players = List.filter (fun player -> player.id <> id) t.players }
  ;;

  let is_repaired t generator = generator.work >= t.repair_work

  let workers t place role =
    let is_there player = player.role = role && is_next_to player.pos place in
    Int.min max_repairers (List.length (List.filter is_there t.players))
  ;;

  let repair t generator =
    let quieter =
      { generator with is_busy = false; loud_for = Int.max 0 (generator.loud_for - 1) }
    in
    if is_repaired t generator
    then quieter
    else (
      let repairers = workers t generator.place Human in
      let work = generator.work + repairers in
      let generator = { quieter with work; is_busy = repairers > 0 } in
      if is_repaired t generator
      then { generator with is_busy = false; loud_for = Rules.ticks t.rules ~seconds:3. }
      else generator)
  ;;

  (* A shelf falls if a human on it or next to it wants it, unless a zombie is there. *)
  let drop_shelves t ~drops =
    let is_dropped shelf =
      let place = shelf.shelf_place in
      List.exists
        (fun player ->
          player.role = Human
          && (player.pos = place || is_next_to player.pos place)
          && drops player.id)
        t.players
      && not (List.exists (fun p -> p.role = Zombie && p.pos = place) t.players)
    in
    let drop shelf =
      match shelf.state with
      | Standing when is_dropped shelf ->
        { shelf with state = Fallen { work = t.barricade_work } }
      | Standing | Fallen _ | Broken -> shelf
    in
    { t with shelves = Iarray.map drop t.shelves }
  ;;

  let break t shelf =
    match shelf.state with
    | Standing | Broken -> shelf
    | Fallen { work } ->
      let work = work - workers t shelf.shelf_place Zombie in
      { shelf with state = (if work > 0 then Fallen { work } else Broken) }
  ;;

  let is_blocked t pos =
    Iarray.exists
      (fun { shelf_place; state } ->
        match state with
        | Fallen _ -> shelf_place = pos
        | Standing | Broken -> false)
      t.shelves
  ;;

  (* How many steps into the dark it is, or [Level.far] if there is no light. *)
  let[@zero_alloc] from_light t (({ x; y; z } : Level.pos) @ local) =
    if t.still_needed = 0 then Level.distance t.level t.from_exits ~x ~y ~z else Level.far
  ;;

  let[@zero_alloc] in_daylight t (pos @ local) = from_light t pos < Level.far

  (* Zombies don't climb, nor go into the light. Those who were there when it came can only
     leave. *)
  let can_stand t player pos =
    player.role = Human
    || ((not (is_blocked t pos))
        && ((not (in_daylight t pos)) || from_light t pos > from_light t player.pos))
  ;;

  let step ?(drops = fun _ -> false) t ~moves ~elapsed =
    let t = drop_shelves t ~drops in
    let exits_are_open = t.still_needed = 0 in
    (* Where each player comes from, goes to, and is taken by the stairs. *)
    let steps =
      List.map
        (fun player ->
          let target =
            match moves player.id with
            | None -> player.pos
            | Some direction -> move t.level ~exits_are_open player direction
          in
          let pos = Level.follow_stairs t.level target in
          if can_stand t player pos
          then (player, target, pos)
          else (player, player.pos, player.pos))
        t.players
    in
    let infected, crossed =
      List.fold_left
        (fun (infected, crossed) (player, target, pos) ->
          match player.role with
          | Zombie -> (Pos_set.add pos infected, Way_set.add (target, player.pos) crossed)
          | Human -> (infected, crossed))
        (Pos_set.empty, Way_set.empty)
        steps
    in
    let finish (player, target, pos) =
      match player.role with
      | Human
        when (not (in_daylight t pos))
             && (Pos_set.mem pos infected || Way_set.mem (player.pos, target) crossed) ->
        { player with role = Zombie; pos }
      | Human | Zombie -> { player with pos }
    in
    let moved = List.map finish steps in
    let catchers =
      List.map2
        (fun ((before, target, pos) as step) after ->
          let touches (zombie, zombie_target, zombie_pos) =
            zombie.role = Zombie
            && (zombie_pos = pos || (zombie_target = before.pos && zombie.pos = target))
          in
          if before.role = after.role
          then []
          else List.filter_map
                 (fun ((zombie, _, _) as other) ->
                   if other != step && touches other then Some zombie.id else None)
                 steps)
        steps
        moved
    in
    let escaped, players =
      List.partition (fun player -> Level.tile t.level player.pos = Exit) moved
    in
    let t =
      { t with
        players;
        escaped = List.map (fun player -> player.id) escaped @ t.escaped;
        catchers = List.concat (t.catchers :: catchers);
        elapsed
      }
    in
    let generators = Iarray.map (repair t) t.generators in
    let count generators =
      Iarray.fold_left (fun n g -> if is_repaired t g then n + 1 else n) 0 generators
    in
    let repaired = count generators - count t.generators in
    { t with
      generators;
      shelves = Iarray.map (break t) t.shelves;
      still_needed = Int.max 0 (t.still_needed - repaired)
    }
  ;;
end :
sig
  (** Players have distinct ids and stand on walkable cells. *)
  type t = private
    { rules : Rules.t;
      level : Level.t;
      players : player list;  (** Those who are inside. *)
      first_zombies : int list;
      escaped : int list;
      catchers : int list;  (** Who infected someone, once for each time. *)
      generators : generator iarray;
      shelves : shelf iarray;
      exits : Level.pos iarray;
      from_exits : Level.distances;  (** As far as the light of the day comes. *)
      stairs_up : Level.pos iarray;
      stairs_down : Level.pos iarray;
      repair_work : int;  (** What it takes to repair a generator. *)
      barricade_work : int;  (** What it takes to break a shelf that fell. *)
      still_needed : int;  (** The generators to repair before the exits open. *)
      elapsed : float  (** Seconds since the start. *)
    }

  (** Generates a level, puts the players on it and picks the first zombie, among
      [first_zombies] if any of them plays. One player alone is a human. *)
  val start : ?first_zombies:int list -> rng:Random.State.t -> Rules.t -> int list -> t

  val remove_player : t -> int -> t

  (** One tick, [elapsed] seconds after the start: every player makes their move, if they
      have one, then takes the staircase they stand on. The zombies infect the humans they
      share a cell with, or have just swapped cells with. The other humans get out if they
      are on an exit, or repair the generators next to them. Once the exits are open, there
      is daylight near them: humans in it are safe, and zombies can't go there.

      Before all that, the shelves fall that humans next to them want to [drop]. In the end,
      zombies weaken the barricades next to them. *)
  val step
    :  ?drops:(int -> bool)
    -> t
    -> moves:(int -> move option)
    -> elapsed:float
    -> t

  val in_daylight : t -> Level.pos @ local -> bool
  [@@zero_alloc]

  (** Trusts that the level fits the rules and the players the level. For tests. *)
  val make_unsafe : Rules.t -> Level.t -> player list -> t
end)

open struct
  let is_human player = player.role = Human
  let is_zombie player = player.role = Zombie

  (* They all quit, so nobody keeps the humans in. *)
  let zombies_gave_up t = t.first_zombies <> [] && not (List.exists is_zombie t.players)
end

let is_over t =
  (not (List.exists is_human t.players))
  || zombies_gave_up t
  || t.elapsed >= float (Rules.config t.rules).time_limit
;;

(** What to tell a player of a game that is over. *)
let result t id =
  let humans = List.filter is_human t.players in
  let is_first player = List.mem player.id t.first_zombies in
  let infected = List.filter (fun p -> is_zombie p && not (is_first p)) t.players in
  let is_in players = List.exists (fun player -> player.id = id) players in
  let free = zombies_gave_up t in
  { fate =
      (if List.mem id t.escaped || (free && is_in humans)
       then Escaped
       else if is_in humans
       then Left_behind
       else if List.mem id t.first_zombies
       then First_zombie
       else Infected);
    escaped = (List.length t.escaped + if free then List.length humans else 0);
    infected = List.length infected;
    left_behind = (if free then 0 else List.length humans);
    catches = List.length (List.filter (( = ) id) t.catchers)
  }
;;

(** Whether they were in this game when it ended. *)
let has_played t id =
  List.mem id t.escaped || List.exists (fun player -> player.id = id) t.players
;;

(** A point to escape, and one for each human caught. *)
let points { fate; catches; _ } =
  catches
  +
  match fate with
  | Escaped -> 1
  | Infected | Left_behind | First_zombie -> 0
;;

(** Through whose eyes those who escaped see the rest of the game. There is someone until
    it is over. *)
let to_watch t = List.find_opt is_human t.players

(** Working memory to draw views, for all the games of a domain. *)
type canvas =
  { visibility : Visibility.t;
    builder : View.Builder.t
  }

let canvas () =
  { visibility = Visibility.create ();
    builder = View.Builder.create ~max_cells:Visibility.max_cells
  }
;;

open struct
  let[@zero_alloc] tile_of_role = function
    | Human -> View.Human
    | Zombie -> View.Zombie
  ;;

  let[@zero_alloc] tile_of_cell : Level.tile -> View.tile = function
    | Empty | Shelf -> Floor
    | Wall | Outside -> Wall
    | Glass -> Glass
    | Stairs_up -> Stairs_up
    | Stairs_down -> Stairs_down
    (* Drawn separately, as they change during the game. *)
    | Generator | Exit -> Floor
  ;;

  let[@zero_alloc] draw_player { visibility; builder } ~(from : Level.pos) player =
    let ({ x; y; z } : Level.pos) = player.pos in
    if z = from.z && Visibility.claim visibility ~x ~y
    then
      View.Builder.add builder ~x:(x - from.x) ~y:(y - from.y) (tile_of_role player.role)
  ;;

  let[@zero_alloc] rec draw_players canvas ~from role = function
    | [] -> ()
    | player :: players ->
      if player.role == role then draw_player canvas ~from player;
      draw_players canvas ~from role players
  ;;

  let[@zero_alloc] is_at (pos : Level.pos) ~x ~y ~z = pos.x = x && pos.y = y && pos.z = z

  (* The lamps of the generator there. The last is only lit when it works. *)
  let[@zero_alloc] rec lamps generators ~work ~x ~y ~z i =
    if i = Iarray.length generators
    then 0
    else (
      let generator = Iarray.get generators i in
      if is_at generator.place ~x ~y ~z
      then Int.min generator.work work * View.lamps / work
      else lamps generators ~work ~x ~y ~z (i + 1))
  ;;

  (* What is left of the shelf there. *)
  let[@zero_alloc] rec draw_shelf t builder ~dx ~dy ~x ~y ~z i =
    if i < Iarray.length t.shelves
    then (
      let shelf = Iarray.get t.shelves i in
      if is_at shelf.shelf_place ~x ~y ~z
      then (
        match shelf.state with
        | Standing -> View.Builder.add builder ~x:dx ~y:dy Shelf
        | Broken -> View.Builder.add builder ~x:dx ~y:dy Floor
        | Fallen { work } ->
          let planks = ((work * View.planks) + t.barricade_work - 1) / t.barricade_work in
          View.Builder.add_barricade builder ~x:dx ~y:dy ~planks)
      else draw_shelf t builder ~dx ~dy ~x ~y ~z (i + 1))
  ;;

  let[@zero_alloc] rec draw_cells ({ visibility; builder } as canvas) t ~from i =
    let i = Visibility.next_unclaimed visibility i in
    if i >= 0
    then (
      let x = Visibility.cell_x visibility i
      and y = Visibility.cell_y visibility i in
      let ({ x = px; y = py; z } : Level.pos) = from in
      let dx = x - px
      and dy = y - py in
      (match Level.get t.level ~x ~y ~z with
       | Generator ->
         let lamps = lamps t.generators ~work:t.repair_work ~x ~y ~z 0 in
         View.Builder.add_generator builder ~x:dx ~y:dy ~lamps
       | Shelf -> draw_shelf t builder ~dx ~dy ~x ~y ~z 0
       | Exit ->
         let is_open = t.still_needed = 0 in
         View.Builder.add builder ~x:dx ~y:dy (if is_open then Exit_open else Exit_closed)
       | Empty when in_daylight t (stack_ { x; y; z }) ->
         View.Builder.add builder ~x:dx ~y:dy Daylight
       | tile -> View.Builder.add builder ~x:dx ~y:dy (tile_of_cell tile));
      draw_cells canvas t ~from (i + 1))
  ;;

  let[@zero_alloc] draw_level canvas t viewer =
    let config = Rules.config t.rules in
    let radius =
      match viewer.role with
      | Human -> config.human_view_radius
      | Zombie -> config.zombie_view_radius
    in
    let from = viewer.pos in
    Visibility.scan canvas.visibility t.level ~from ~radius;
    View.Builder.start canvas.builder ~floor:from.z;
    (* On a shared cell players see themselves first, then zombies: the first to
       claim a cell is the one shown. *)
    draw_player canvas ~from viewer;
    draw_players canvas ~from Zombie t.players;
    draw_players canvas ~from Human t.players;
    draw_cells canvas t ~from 0
  ;;

  (* Humans hear their heart when a zombie is near, even behind a wall. *)
  let[@zero_alloc] rec danger (from : Level.pos) players worst =
    match players with
    | [] -> worst
    | { role = Human; _ } :: players -> danger from players worst
    | { role = Zombie; pos; _ } :: players ->
      let dx = pos.x - from.x
      and dy = pos.y - from.y in
      let distance = (dx * dx) + (dy * dy) in
      let level =
        if pos.z <> from.z || distance > 64
        then 0
        else if distance > 25
        then 1
        else if distance > 9
        then 2
        else 3
      in
      danger from players (Int.max worst level)
  ;;

  (* Going to another floor takes long. *)
  let[@zero_alloc] distance (a : Level.pos) (b : Level.pos) =
    Int.max (abs (a.x - b.x)) (abs (a.y - b.y)) + (50 * abs (a.z - b.z))
  ;;

  (* Which generator a player would go to, or -1. *)
  let[@zero_alloc] rec nearest_generator t viewer i ~best =
    if i = Iarray.length t.generators
    then best
    else (
      let generator = Iarray.get t.generators i in
      let away = distance viewer.pos generator.place in
      let matters =
        match viewer.role with
        | Human -> generator.work < t.repair_work
        | Zombie -> generator.loud_for > 0 || (generator.is_busy && away <= Rules.hearing)
      in
      let is_better =
        matters
        && (best < 0 || away < distance viewer.pos (Iarray.get t.generators best).place)
      in
      nearest_generator t viewer (i + 1) ~best:(if is_better then i else best))
  ;;

  (* Which of these places on the floor of the player is the nearest, or -1. *)
  let[@zero_alloc] rec nearest_place (places : Level.pos iarray) viewer i ~best =
    if i = Iarray.length places
    then best
    else (
      let away = distance viewer.pos (Iarray.get places i) in
      let is_better = best < 0 || away < distance viewer.pos (Iarray.get places best) in
      nearest_place places viewer (i + 1) ~best:(if is_better then i else best))
  ;;

  (* The nearest of the eight directions. *)
  let[@zero_alloc] set_hint builder (from : Level.pos) (goal : Level.pos) way =
    let dx = goal.x - from.x
    and dy = goal.y - from.y in
    let step d ~other = if 2 * abs d <= abs other then 0 else Int.compare d 0 in
    if dx <> 0 || dy <> 0
    then View.Builder.set_hint builder way ~dx:(step dx ~other:dy) ~dy:(step dy ~other:dx)
  ;;

  let[@zero_alloc] point_to builder t viewer (goal : Level.pos) =
    let from = viewer.pos in
    if goal.z = from.z
    then set_hint builder from goal Straight
    else (
      let is_above = goal.z > from.z in
      let stairs = if is_above then t.stairs_up else t.stairs_down in
      let nearest = nearest_place stairs viewer 0 ~best:(-1) in
      if nearest >= 0 && (Iarray.get stairs nearest).z = from.z
      then
        set_hint
          builder
          from
          (Iarray.get stairs nearest)
          (if is_above then By_stairs_up else By_stairs_down))
  ;;

  let[@zero_alloc] draw_status builder t viewer (stage : View.stage) =
    let needed = t.still_needed in
    let danger =
      match viewer.role with
      | Human when not (in_daylight t viewer.pos) -> danger viewer.pos t.players 0
      | Human | Zombie -> 0
    in
    let time_limit = (Rules.config t.rules).time_limit in
    let seconds_left = time_limit - Float.to_int t.elapsed in
    View.Builder.set_status builder stage ~needed ~danger ~seconds_left;
    if needed = 0 && viewer.role = Human
    then (
      let exit = nearest_place t.exits viewer 0 ~best:(-1) in
      if exit >= 0 then point_to builder t viewer (Iarray.get t.exits exit))
    else (
      let generator = nearest_generator t viewer 0 ~best:(-1) in
      if generator >= 0
      then point_to builder t viewer (Iarray.get t.generators generator).place)
  ;;
end

(** Draws what a player of the game sees on the canvas, where it stays until the next
    drawing. [last_seen_from] is where they were in the last view they got of this game. It
    can be for someone else, who is watching. *)
let[@zero_alloc] draw
  t
  canvas
  ~(stage : View.stage)
  ~(last_seen_from : Level.pos or_null)
  viewer
  =
  draw_level canvas t viewer;
  draw_status canvas.builder t viewer stage;
  match last_seen_from with
  | Null -> ()
  | This from ->
    View.Builder.set_moved
      canvas.builder
      ~dx:(viewer.pos.x - from.x)
      ~dy:(viewer.pos.y - from.y)
;;

(** What the given player sees. [None] if they are not in the game. *)
let view ?last_seen_from t canvas id =
  match List.find_opt (fun player -> player.id = id) t.players with
  | None -> None
  | Some viewer ->
    let last_seen_from =
      match last_seen_from with
      | None -> Null
      | Some pos -> This pos
    in
    draw t canvas ~stage:Playing ~last_seen_from viewer;
    Some (View.Builder.finish canvas.builder)
;;

(** What a player sees while waiting for the game to start: the corner of an empty
    map. *)
let waiting_view canvas rules =
  let config = Rules.config rules in
  let visible_part size = Int.min size (View.max_offset + 1) in
  let level =
    Level.init
      ~width:(visible_part config.width)
      ~height:(visible_part config.height)
      ~floors:1
      (fun _ -> Empty)
  in
  let viewer = { id = 0; role = Human; pos = { x = 0; y = 0; z = 0 } } in
  draw_level canvas (make_unsafe rules level []) viewer;
  View.Builder.finish canvas.builder
;;
