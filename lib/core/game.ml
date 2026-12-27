(** The rules of a running game, with neither I/O nor clocks: a [t] is an immutable
    value and every function here returns a new one. *)

type role =
  | Human
  | Zombie

type move = Level.move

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
    ways : Level.ways;  (** To go there. *)
    lamps : Sides.t;  (** It works when all are lit. *)
    panels : (Sides.side * Wiring.t) list;
        (** Each lights the lamp of its side when it is solved. There are none if there are
            breakers. *)
    is_busy : bool;  (** Someone is repairing it. *)
    loud_for : int  (** The ticks during which it is still heard, after it was repaired. *)
  }

(** Where a human was, and at which tick. *)
type track =
  { from : Level.pos;
    left_at : int
  }

(** Who took a staircase, from which floor, and at which tick. *)
type climb =
  { climber : int;
    from_floor : int;
    climbed_at : int
  }

(** A zombie who can't lunge before a tick. *)
type rest =
  { lunger : int;
    ready_at : int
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

  (* Exits, once open, are for humans only. No staircase leads back for a while. *)
  let move level ~exits_are_open ~climbs player (move : move) =
    let pos = player.pos in
    let moved = Level.next_to pos move in
    let leads_back () =
      let ({ z; _ } : Level.pos) = Level.follow_stairs level moved in
      List.exists (fun climb -> climb.climber = player.id && climb.from_floor = z) climbs
    in
    let can_enter =
      match Level.tile level moved with
      | Exit -> exits_are_open && player.role = Human
      | Stairs_up | Stairs_down -> not (leads_back ())
      | (Empty | Shelf | Wall | Glass | Generator | Outside) as tile -> Level.walkable tile
    in
    if can_enter then moved else pos
  ;;

  let is_next_to (a : Level.pos) (b : Level.pos) =
    a.z = b.z && abs (a.x - b.x) + abs (a.y - b.y) = 1
  ;;

  let[@zero_alloc] is_heard { place; is_busy; loud_for; _ } (by : Level.pos) =
    loud_for > 0
    || (is_busy
        && place.z = by.z
        && Int.max (abs (place.x - by.x)) (abs (place.y - by.y)) <= Rules.hearing)
  ;;

  let[@zero_alloc] squared_distance (a : Level.pos) (b : Level.pos) =
    let dx = a.x - b.x
    and dy = a.y - b.y in
    (dx * dx) + (dy * dy)
  ;;

  (* More get in each other's way. *)
  let max_breakers = 3

  (* Looking for more would take long, in games with hundreds of players. *)
  let max_tracks = 1000
end

include (struct
  type t =
    { rules : Rules.t;
      level : Level.t;
      seed : int;
      shift : int;
      players : player list;
      first_zombies : int list;
      escaped : int list;
      catchers : int list;
      generators : generator iarray;
      shelves : shelf iarray;
      exits : Level.pos iarray;
      from_exits : Level.distances;
      to_exits : Level.ways;
      tracks : track list;
      in_light : (int * int) list;
      stairs_taken : climb list;
      lunges : rest list;
      facing : (int * move) list;
      clues : (int * int) list;
      stairs_up : Level.pos list;
      stairs_down : Level.pos list;
      ticks : int;
      max_age_of_tracks : int;
      scent_after : int;
      scent_lasts : int;
      max_ticks_in_light : int;
      barricade_work : int;
      still_needed : int;
      elapsed : float
    }

  let next_to_generator (place : Level.pos) side : Level.pos =
    { place with x = place.x + Sides.dx side; y = place.y + Sides.dy side }
  ;;

  (* Its puzzle, on the sides that humans can go to. *)
  let make_generator ~rng rules level place =
    let sides =
      List.filter
        (fun side ->
          match Level.tile level (next_to_generator place side) with
          | Empty | Shelf -> true
          | Wall | Glass | Generator | Exit | Stairs_up | Stairs_down | Outside -> false)
        Sides.all
    in
    let lamps, panels =
      match (Rules.config rules).repair with
      | `Breakers -> (Sides.scramble rng sides, [])
      | `Panels ->
        (* On opposite sides if it can be: a human alone has to walk around. *)
        let is_pair pair = List.for_all (fun side -> List.mem side sides) pair in
        let sides =
          match List.filter is_pair Sides.[ [ Left; Right ]; [ Up; Down ] ] with
          | [] -> List.filteri (fun i _ -> i < 2) sides
          | pairs -> List.nth pairs (Random.State.int rng (List.length pairs))
        in
        ( List.fold_left (fun lamps side -> Sides.set lamps side Dark) Sides.none sides,
          List.map (fun side -> (side, Wiring.make rng)) sides )
    in
    { place; ways = Level.ways level [ place ]; lamps; panels; is_busy = false; loud_for = 0 }
  ;;

  let make_unsafe ?(seed = 0) ?(shift = 0) ?rng rules level players =
    let rng = Option.value rng ~default:(Random.State.make [| seed |]) in
    let generators =
      Iarray.map
        (make_generator ~rng rules level)
        (Level.find_all level Generator)
    in
    let is_zombie player = player.role = Zombie in
    let exits = Level.find_all level Exit in
    { rules;
      level;
      seed;
      shift;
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
      to_exits = Level.ways level (Iarray.to_list exits);
      tracks = [];
      in_light = [];
      stairs_taken = [];
      lunges = [];
      facing = [];
      clues = [];
      stairs_up = Iarray.to_list (Level.find_all level Stairs_up);
      stairs_down = Iarray.to_list (Level.find_all level Stairs_down);
      ticks = 0;
      scent_after = Rules.scent_after rules;
      scent_lasts = Rules.scent_lasts rules;
      max_age_of_tracks = Rules.max_age_of_tracks rules;
      max_ticks_in_light = Rules.max_ticks_in_light rules;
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
      ~seed:(Random.State.int rng 65536)
      ~shift:(Random.State.int rng (View.pattern_width * View.pattern_depth))
      ~rng
      rules
      level
      (List.map2 (fun id pos -> { id; role = Human; pos }) humans taken
       @ List.map (fun id -> { id; role = Zombie; pos = far_from taken others }) zombies)
  ;;

  let remove_player t id =
    { t with players = List.filter (fun player -> player.id <> id) t.players }
  ;;

  (* Whether they are at a side with something to do, and which one. *)
  let is_at generator side player =
    player.role = Human
    && player.pos = next_to_generator generator.place side
    &&
    match Sides.get generator.lamps side with
    | No_lamp -> false
    | Dark -> true
    (* What is on a panel no longer changes. *)
    | Lit -> generator.panels = []
  ;;

  (* Between two generators, they see the first one, and only do things to it. *)
  let sees t generator player =
    let is_there { place; lamps; _ } =
      is_next_to player.pos place && not (Sides.works lamps)
    in
    match List.find_opt is_there (Iarray.to_list t.generators) with
    | Some first -> first.place = generator.place
    | None -> false
  ;;

  let flip t ~acts generator =
    let is_flipped side =
      List.exists
        (fun player ->
          acts player.id && is_at generator side player && sees t generator player)
        t.players
    in
    List.fold_left
      (fun generator side ->
        let is_wrong = not (List.mem side (Sides.solution generator.lamps)) in
        { generator with
          lamps = Sides.flip generator.lamps side;
          loud_for =
            (if is_wrong
             then Int.max generator.loud_for (Rules.racket t.rules)
             else generator.loud_for)
        })
      generator
      (List.filter is_flipped Sides.all)
  ;;

  let wire t ~wires generator =
    let panels =
      List.map
        (fun (side, wiring) ->
          let turn wiring player =
            match wires player.id with
            | Some turns when is_at generator side player && sees t generator player ->
              Wiring.with_turns wiring turns
            | Some _ | None -> wiring
          in
          (side, List.fold_left turn wiring t.players))
        generator.panels
    in
    let light lamps (side, wiring) =
      if Wiring.is_solved wiring then Sides.set lamps side Lit else lamps
    in
    { generator with panels; lamps = List.fold_left light generator.lamps panels }
  ;;

  (* Humans do what they do from where they were [before], and are heard where they are. *)
  let repair ~before t ~acts ~wires generator =
    let quieter = { generator with is_busy = false; loud_for = Int.max 0 (generator.loud_for - 1) } in
    if Sides.works generator.lamps || before.still_needed = 0
    then quieter
    else (
      let generator =
        match (Rules.config t.rules).repair with
        | `Breakers -> flip before ~acts quieter
        | `Panels -> wire before ~wires quieter
      in
      if Sides.works generator.lamps
      then { generator with loud_for = Rules.ticks t.rules ~seconds:3. }
      else (
        let is_busy =
          List.exists
            (fun player -> List.exists (fun side -> is_at generator side player) Sides.all)
            t.players
        in
        { generator with is_busy }))
  ;;

  let workers t place role ~max =
    let is_there player = player.role = role && is_next_to player.pos place in
    List.length (List.filteri (fun i _ -> i < max) (List.filter is_there t.players))
  ;;

  (* Whether what they do is for a breaker. *)
  let has_breaker t player =
    t.still_needed > 0
    && Iarray.exists
         (fun generator ->
           generator.panels = []
           && (not (Sides.works generator.lamps))
           && List.exists (fun side -> is_at generator side player) Sides.all)
         t.generators
  ;;

  (* A shelf falls if a human on it or next to it wants it, unless a zombie is there. *)
  let drop_shelves t ~acts =
    let is_dropped shelf =
      let place = shelf.shelf_place in
      List.exists
        (fun player ->
          player.role = Human
          && (player.pos = place || is_next_to player.pos place)
          && acts player.id
          && not (has_breaker t player))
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
      let work = work - workers t shelf.shelf_place Zombie ~max:max_breakers in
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

  let is_resting t id = List.exists (fun rest -> rest.lunger = id) t.lunges

  (* What a player does in a tick. *)
  type step =
    { who : player;
      (* Where they go, and where the stairs take them from there. *)
      target : Level.pos;
      arrival : Level.pos;
      (* The cell in the middle of a lunge. *)
      through : Level.pos option
    }

  (* Whether a zombie would see a human there, but for walls. *)
  let is_close t (zombie : Level.pos) (human : Level.pos) =
    let sight = (Rules.config t.rules).zombie_view_radius + 1 in
    zombie.z = human.z && 4 * squared_distance zombie human <= sight * sight
  ;;

  let clues t generators =
    let humans = List.filter (fun player -> player.role = Human) t.players in
    let has_clue { id; pos; _ } =
      (not (List.mem_assoc id t.clues))
      || List.exists (fun human -> is_close t pos human.pos) humans
      || Iarray.exists (fun generator -> is_heard generator pos) generators
    in
    List.filter_map
      (fun player ->
        match player.role with
        | Human -> None
        | Zombie when has_clue player -> Some (player.id, t.ticks)
        | Zombie -> Some (player.id, List.assoc player.id t.clues))
      t.players
  ;;

  let step ?(acts = fun _ -> false) ?(wires = fun _ -> None) t ~moves ~elapsed =
    let before = t in
    (* Asking a second time could give another answer. *)
    let ids = List.map (fun player -> player.id) t.players in
    let acting = List.filter acts ids
    and wired = List.map (fun id -> (id, wires id)) ids in
    let acts id = List.mem id acting
    and wires id = List.assoc id wired in
    let t = drop_shelves t ~acts in
    let exits_are_open = t.still_needed = 0 in
    let go_to player target =
      let arrival = Level.follow_stairs t.level target in
      if can_stand t player arrival
      then { who = player; target; arrival; through = None }
      else { who = player; target = player.pos; arrival = player.pos; through = None }
    in
    let walk player direction =
      go_to player (move t.level ~exits_are_open ~climbs:t.stairs_taken player direction)
    in
    let directions = List.map (fun player -> (player, moves player.id)) t.players in
    let plan (player, direction) =
      let lunges =
        player.role = Zombie && acts player.id && not (is_resting t player.id)
      in
      let direction =
        match direction with
        | None when lunges -> List.assoc_opt player.id t.facing
        | Some _ | None -> direction
      in
      match direction with
      | None -> go_to player player.pos
      | Some direction ->
        let first = walk player direction in
        (* Nobody lunges beyond a staircase. *)
        if lunges && first.arrival <> player.pos && first.arrival = first.target
        then (
          let second = walk { player with pos = first.arrival } direction in
          if second.arrival = first.arrival
          then first
          else { second with who = player; through = Some first.arrival })
        else first
    in
    let steps = List.map plan directions in
    (* Where a zombie goes at first, to swap cells with someone. *)
    let first { target; through; _ } = Option.value through ~default:target in
    let infected, crossed =
      List.fold_left
        (fun (infected, crossed) ({ who; arrival; through; _ } as step) ->
          match who.role with
          | Zombie ->
            let infected = Pos_set.add arrival infected in
            ( Option.fold through ~none:infected ~some:(fun through ->
                Pos_set.add through infected),
              Way_set.add (first step, who.pos) crossed )
          | Human -> (infected, crossed))
        (Pos_set.empty, Way_set.empty)
        steps
    in
    let finish { who = player; target; arrival = pos; _ } =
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
        (fun step after ->
          let touches zombie =
            zombie.who.role = Zombie
            && (zombie.arrival = step.arrival
                || zombie.through = Some step.arrival
                || (first zombie = step.who.pos && zombie.who.pos = step.target))
          in
          if step.who.role = after.role
          then []
          else
            List.filter_map
              (fun other ->
                if other != step && touches other then Some other.who.id else None)
              steps)
        steps
        moved
    in
    let in_light =
      List.fold_left
        (fun in_light player ->
          if player.role = Human && in_daylight t player.pos
          then (
            let before = Option.value (List.assoc_opt player.id in_light) ~default:0 in
            (player.id, before + 1) :: List.remove_assoc player.id in_light)
          else in_light)
        t.in_light
        moved
    in
    let is_out player =
      Level.tile t.level player.pos = Exit
      ||
      match List.assoc_opt player.id in_light with
      | None -> false
      | Some ticks -> ticks >= t.max_ticks_in_light
    in
    let escaped, players = List.partition is_out moved in
    let left_behind =
      List.filter_map
        (fun { who; arrival; _ } ->
          if who.role = Human && arrival <> who.pos
          then Some { from = who.pos; left_at = t.ticks }
          else None)
        steps
    in
    let stairs_taken =
      let rest = Rules.rest_after_stairs t.rules in
      let climb { who; target; arrival; _ } =
        if arrival = target
        then None
        else Some { climber = who.id; from_floor = target.z; climbed_at = t.ticks }
      in
      List.filter_map climb steps
      @ List.filter (fun { climbed_at; _ } -> climbed_at + rest > t.ticks) t.stairs_taken
    in
    let lunges =
      let ready_at = t.ticks + Rules.rest_after_lunge t.rules in
      let rests step after =
        if Option.is_some step.through || step.who.role <> after.role
        then Some { lunger = after.id; ready_at }
        else None
      in
      List.filter_map Fun.id (List.map2 rests steps moved)
      @ List.filter (fun { ready_at; _ } -> ready_at > t.ticks + 1) t.lunges
    in
    let facing =
      List.filter_map
        (fun (player, direction) ->
          let direction =
            match direction with
            | None -> List.assoc_opt player.id t.facing
            | Some _ -> direction
          in
          Option.map (fun direction -> (player.id, direction)) direction)
        (List.filter (fun (player, _) -> player.role = Zombie) directions)
    in
    let oldest = t.ticks - t.max_age_of_tracks in
    let is_recent i track = i < max_tracks && track.left_at > oldest in
    let t =
      { t with
        players;
        escaped = List.map (fun player -> player.id) escaped @ t.escaped;
        catchers = List.concat (t.catchers :: catchers);
        in_light;
        stairs_taken;
        lunges;
        facing;
        tracks = List.filteri is_recent (left_behind @ t.tracks);
        ticks = t.ticks + 1;
        elapsed
      }
    in
    let generators = Iarray.map (repair ~before t ~acts ~wires) t.generators in
    let count generators =
      Iarray.fold_left (fun n g -> if Sides.works g.lamps then n + 1 else n) 0 generators
    in
    let repaired = count generators - count t.generators in
    { t with
      generators;
      clues = clues t generators;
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
      seed : int;
          (** For clients to decorate the place, all the same way. It tells nothing about the
              level. *)
      shift : int;
          (** Never sent: it hides where players are. See [View.place_in_pattern]. *)
      players : player list;  (** Those who are inside. *)
      first_zombies : int list;
      escaped : int list;
      catchers : int list;  (** Who infected someone, once for each time. *)
      generators : generator iarray;
      shelves : shelf iarray;
      exits : Level.pos iarray;
      from_exits : Level.distances;  (** As far as the light of the day comes. *)
      to_exits : Level.ways;
      tracks : track list;  (** The last ones first. *)
      in_light : (int * int) list;
          (** For how many ticks some humans have been in the light. *)
      stairs_taken : climb list;
          (** Only the last ones, which can't be taken back yet. *)
      lunges : rest list;  (** Only of those who can't lunge yet. *)
      facing : (int * move) list;  (** Where zombies last went, or tried to. *)
      clues : (int * int) list;
          (** When each zombie last had a human close to them, or heard one, or became one. *)
      stairs_up : Level.pos list;
      stairs_down : Level.pos list;
      ticks : int;  (** Since the start. *)
      max_age_of_tracks : int;  (** In ticks. *)
      scent_after : int;
      scent_lasts : int;
      max_ticks_in_light : int;
      barricade_work : int;  (** What it takes to break a shelf that fell. *)
      still_needed : int;  (** The generators to repair before the exits open. *)
      elapsed : float  (** Seconds since the start. *)
    }

  (** Generates a level, puts the players on it and picks the first zombie, among
      [first_zombies] if any of them plays. One player alone is a human. *)
  val start : ?first_zombies:int list -> rng:Random.State.t -> Rules.t -> int list -> t

  val remove_player : t -> int -> t

  (** One tick, [elapsed] seconds after the start: every player makes their move, if they
      have one, then takes the staircase they stand on, and can't take one back for a while.
      The zombies infect the humans they share a cell with, or have just swapped cells with.
      The other humans get out if they are on an exit, or repair the generators next to them.
      Once the exits are open, there is daylight near them: humans in it are safe, and zombies
      can't go there.

      Shelves fall next to humans who want to [act], before all that. A
      zombie who does lunges: they go two cells in the direction they move or last moved, and
      infect who is on the way as well. They need some rest before they can again. In the end,
      zombies weaken the barricades next to them. Humans who stay in the light count as out
      after a while.

      Humans next to a generator who [act] flip the breaker on their side, instead of a
      shelf. If it isn't one that had to be, every zombie hears it. If there are panels, the
      [wires] of the one in front of them are as they say. *)
  val step
    :  ?acts:(int -> bool)
    -> ?wires:(int -> Wiring.turns option)
    -> t
    -> moves:(int -> move option)
    -> elapsed:float
    -> t

  val in_daylight : t -> Level.pos @ local -> bool
  [@@zero_alloc]

  (** Trusts that the level fits the rules and the players the level. Generators are drawn
      with [rng], or else from the seed. *)
  val make_unsafe
    :  ?seed:int
    -> ?shift:int
    -> ?rng:Random.State.t
    -> Rules.t -> Level.t -> player list -> t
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

(** Two points to escape, and one for each human caught. *)
let points { fate; catches; _ } =
  catches
  +
  match fate with
  | Escaped -> 2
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
    (* There can be someone on each. *)
    builder = View.Builder.create ~max_cells:(2 * Visibility.max_cells)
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
    if z = from.z && Visibility.occupy visibility ~x ~y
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

  let[@zero_alloc] rec lamps generators ~x ~y ~z i =
    if i = Iarray.length generators
    then Sides.none
    else (
      let generator = Iarray.get generators i in
      if is_at generator.place ~x ~y ~z
      then generator.lamps
      else lamps generators ~x ~y ~z (i + 1))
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

  let[@zero_alloc] draw_cell t builder ~(from : Level.pos) ~x ~y =
    let z = from.z in
    let dx = x - from.x
    and dy = y - from.y in
    match Level.get t.level ~x ~y ~z with
    | Generator ->
      let lamps = lamps t.generators ~x ~y ~z 0 in
      View.Builder.add_generator builder ~x:dx ~y:dy ~lamps
    | Shelf -> draw_shelf t builder ~dx ~dy ~x ~y ~z 0
    | Exit ->
      let is_open = t.still_needed = 0 in
      View.Builder.add builder ~x:dx ~y:dy (if is_open then Exit_open else Exit_closed)
    | Empty when in_daylight t (stack_ { x; y; z }) ->
      View.Builder.add builder ~x:dx ~y:dy Daylight
    | tile -> View.Builder.add builder ~x:dx ~y:dy (tile_of_cell tile)
  ;;

  (* The freshest come first. They don't show on what isn't just the floor. *)
  let[@zero_alloc] rec draw_tracks { visibility; builder } t ~(from : Level.pos) ~max_age =
    function
    | [] -> ()
    | { from = { x; y; z } as place; left_at } :: tracks ->
      if z = from.z
         && Level.get t.level ~x ~y ~z = Empty
         && (not (in_daylight t place))
         && Visibility.claim visibility ~x ~y
      then (
        let age = Int.min (max_age - 1) (t.ticks - 1 - left_at) in
        let freshness = View.freshest - (age * View.freshest / max_age) in
        View.Builder.add_tracks builder ~x:(x - from.x) ~y:(y - from.y) ~freshness);
      draw_tracks { visibility; builder } t ~from ~max_age tracks
  ;;

  let[@zero_alloc] rec draw_cells ({ visibility; builder } as canvas) t ~from i =
    let i = Visibility.next_unclaimed visibility i in
    if i >= 0
    then (
      let x = Visibility.cell_x visibility i
      and y = Visibility.cell_y visibility i in
      draw_cell t builder ~from ~x ~y;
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
    let _ : bool = Visibility.claim canvas.visibility ~x:from.x ~y:from.y in
    draw_cell t canvas.builder ~from ~x:from.x ~y:from.y;
    View.Builder.take_as_under canvas.builder;
    if viewer.role = Zombie
    then draw_tracks canvas t ~from ~max_age:t.max_age_of_tracks t.tracks;
    draw_cells canvas t ~from 0;
    (* People hide nothing. On a shared cell players see themselves first, then zombies: the
       first to occupy a cell is the one shown. *)
    draw_player canvas ~from viewer;
    draw_players canvas ~from Zombie t.players;
    draw_players canvas ~from Human t.players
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

  let[@zero_alloc] rec last_clue id = function
    | [] -> 0
    | (other, tick) :: _ when Int.equal other id -> tick
    | _ :: others -> last_clue id others
  ;;

  (* For a while each time they have been lost for that long. *)
  let[@zero_alloc] smells t viewer =
    match viewer.role with
    | Human -> false
    | Zombie ->
      let lost_for = t.ticks - last_clue viewer.id t.clues in
      lost_for >= t.scent_after && lost_for mod t.scent_after < t.scent_lasts
  ;;

  (* On the closest floor first. *)
  let[@zero_alloc] is_closer ~(from : Level.pos) (a : Level.pos) (b : Level.pos) =
    let floors = Int.compare (abs (a.z - from.z)) (abs (b.z - from.z)) in
    floors < 0 || (floors = 0 && squared_distance from a < squared_distance from b)
  ;;

  let[@zero_alloc] rec closest ~from (best : Level.pos or_null) places : Level.pos or_null =
    match (places, best) with
    | [], _ -> best
    | place :: places, This best when not (is_closer ~from place best) ->
      closest ~from (This best) places
    | place :: places, _ -> closest ~from (This place) places
  ;;

  let[@zero_alloc] rec closest_human ~from (best : Level.pos or_null) players
    : Level.pos or_null
    =
    match (players, best) with
    | [], _ -> best
    | { role = Zombie; _ } :: players, _ -> closest_human ~from best players
    | { pos; _ } :: players, This best when not (is_closer ~from pos best) ->
      closest_human ~from (This best) players
    | { pos; _ } :: players, _ -> closest_human ~from (This pos) players
  ;;

  let[@zero_alloc] draw_scent builder t viewer =
    let from = viewer.pos in
    let show way (place : Level.pos or_null) =
      match place with
      | Null -> ()
      | This { x; y; _ } -> View.Builder.set_scent builder way ~dx:(x - from.x) ~dy:(y - from.y)
    in
    match closest_human ~from Null t.players with
    | Null -> ()
    | This { z; _ } as human ->
      if z = from.z
      then show Straight human
      else if z > from.z
      then show By_stairs_up (closest ~from Null t.stairs_up)
      else show By_stairs_down (closest ~from Null t.stairs_down)
  ;;

  (* Which generator a player would go to, or -1. [least] is how far it is. *)
  let[@zero_alloc] rec nearest_generator t viewer i ~best ~least =
    if i = Iarray.length t.generators
    then best
    else (
      let generator = Iarray.get t.generators i in
      let ({ x; y; z } : Level.pos) = viewer.pos in
      let steps = Level.steps t.level generator.ways ~x ~y ~z in
      let matters =
        match viewer.role with
        | Human -> not (Sides.works generator.lamps)
        | Zombie -> is_heard generator viewer.pos
      in
      if matters && steps < least
      then nearest_generator t viewer (i + 1) ~best:i ~least:steps
      else nearest_generator t viewer (i + 1) ~best ~least)
  ;;

  (* Whether one can walk from a cell to the other in a straight line, more or less. *)
  let[@zero_alloc] is_straight level ~x ~y ~z ~to_x ~to_y =
    let dx = to_x - x
    and dy = to_y - y in
    let count = 2 * Int.max (abs dx) (abs dy) in
    (* Rounds to the nearest, the same on both sides. *)
    let[@inline] along d i =
      let twice = 2 * abs d * i in
      Int.compare d 0 * ((twice + count) / (2 * count))
    in
    let is_free = ref true in
    for i = 1 to count - 1 do
      let x' = x + along dx i
      and y' = y + along dy i in
      if not (x' = to_x && y' = to_y)
      then (
        match Level.get level ~x:x' ~y:y' ~z with
        | Empty | Shelf -> ()
        | Stairs_up | Stairs_down | Wall | Glass | Generator | Exit | Outside ->
          is_free := false)
    done;
    !is_free
  ;;

  (* The nearest of the eight directions. *)
  let[@inline] [@zero_alloc] to_step d ~other =
    if 2 * abs d <= abs other then 0 else Int.compare d 0
  ;;

  (* Follows the shortest way until it leaves the floor or is over. The hint is the direction
     of the last place on it that is straight ahead. *)
  let[@zero_alloc] point_to builder t viewer ways =
    let ({ x = from_x; y = from_y; z } : Level.pos) = viewer.pos in
    let level = t.level in
    let from_here = Level.steps level ways ~x:from_x ~y:from_y ~z in
    let[@inline] steps_from ~x ~y ~dx ~dy =
      let x = x + dx
      and y = y + dy in
      match Level.get level ~x ~y ~z with
      | Empty | Shelf | Stairs_up | Stairs_down | Generator | Exit ->
        Level.steps level ways ~x ~y ~z
      | Wall | Glass | Outside -> Level.no_way
    in
    let x = ref from_x
    and y = ref from_y
    and hint_x = ref from_x
    and hint_y = ref from_y
    and left = ref from_here
    and first_dx = ref 0
    and first_dy = ref 0
    and is_in_line = ref true
    and way = ref View.Straight in
    if from_here > 0 && from_here < Level.no_way
    then (
      while !left > 0 do
        let next = !left - 1 in
        let[@inline] is_next ~by_stairs ~dx ~dy =
          steps_from ~x:!x ~y:!y ~dx ~dy = next
          &&
          match Level.get level ~x:(!x + dx) ~y:(!y + dy) ~z with
          | Stairs_up | Stairs_down -> by_stairs
          | Empty | Shelf | Wall | Glass | Generator | Exit | Outside -> not by_stairs
        in
        (* If other ways are as short, one stays on the floor: the staircase may be one that
           they have just taken, and can't take back yet. *)
        let by_stairs =
          not
            (is_next ~by_stairs:false ~dx:0 ~dy:(-1)
             || is_next ~by_stairs:false ~dx:0 ~dy:1
             || is_next ~by_stairs:false ~dx:(-1) ~dy:0
             || is_next ~by_stairs:false ~dx:1 ~dy:0)
        in
        let[@inline] leads ~dx ~dy = is_next ~by_stairs ~dx ~dy in
        if leads ~dx:0 ~dy:(-1)
        then decr y
        else if leads ~dx:0 ~dy:1
        then incr y
        else if leads ~dx:(-1) ~dy:0
        then decr x
        else incr x;
        left := next;
        if next = from_here - 1
        then (
          first_dx := !x - from_x;
          first_dy := !y - from_y);
        (match Level.get level ~x:!x ~y:!y ~z with
         | Stairs_up ->
           way := By_stairs_up;
           left := 0
         | Stairs_down ->
           way := By_stairs_down;
           left := 0
         | Empty | Shelf | Wall | Glass | Generator | Exit | Outside -> ());
        if !is_in_line
        then
          (* A way that turns back only passes there later. *)
          if abs (!x - from_x) + abs (!y - from_y) = from_here - next
             && is_straight level ~x:from_x ~y:from_y ~z ~to_x:!x ~to_y:!y
          then (
            hint_x := !x;
            hint_y := !y)
          else is_in_line := false
      done;
      let dx = !hint_x - from_x
      and dy = !hint_y - from_y in
      let step_x = to_step dx ~other:dy
      and step_y = to_step dy ~other:dx in
      let[@inline] is_detour ~dx ~dy =
        match Level.get level ~x:(from_x + dx) ~y:(from_y + dy) ~z with
        | Empty | Shelf | Stairs_up | Stairs_down ->
          steps_from ~x:from_x ~y:from_y ~dx ~dy <> from_here - 1
        | Wall | Glass | Generator | Exit | Outside -> false
      in
      (* Nobody walks along a diagonal: either of its sides must do, or there is only one way
         to start. *)
      if step_x <> 0
         && step_y <> 0
         && (is_detour ~dx:step_x ~dy:0 || is_detour ~dx:0 ~dy:step_y)
      then View.Builder.set_hint builder !way ~dx:!first_dx ~dy:!first_dy
      else View.Builder.set_hint builder !way ~dx:step_x ~dy:step_y)
  ;;

  let[@zero_alloc] rec count_catches id count = function
    | [] -> count
    | catcher :: catchers ->
      count_catches id (if Int.equal catcher id then count + 1 else count) catchers
  ;;

  let[@zero_alloc] rec ticks_in_light id = function
    | [] -> 0
    | (other, ticks) :: _ when Int.equal other id -> ticks
    | _ :: others -> ticks_in_light id others
  ;;

  let[@zero_alloc] rec ticks_of_rest t id = function
    | [] -> 0
    | { lunger; ready_at } :: _ when Int.equal lunger id -> ready_at - t.ticks
    | _ :: others -> ticks_of_rest t id others
  ;;

  (* How many seconds before they count as out or can lunge again, rounded up. *)
  let[@zero_alloc] countdown t viewer =
    let ticks =
      match viewer.role with
      | Zombie -> ticks_of_rest t viewer.id t.lunges
      | Human ->
        if in_daylight t viewer.pos
        then t.max_ticks_in_light - ticks_in_light viewer.id t.in_light
        else 0
    in
    Float.to_int (Float.ceil (float ticks *. (Rules.config t.rules).tick_delta))
  ;;

  let[@zero_alloc] rec draw_panel builder side = function
    | [] -> ()
    | (other, wiring) :: others ->
      if other == side
      then View.Builder.set_panel builder wiring
      else draw_panel builder side others
  ;;

  (* What the viewer can do to the generator that they are next to. *)
  let[@zero_alloc] rec draw_task builder t (viewer : Level.pos) i =
    if i < Iarray.length t.generators
    then (
      let { place; lamps; panels; _ } = Iarray.get t.generators i in
      let dx = viewer.x - place.x
      and dy = viewer.y - place.y in
      if viewer.z = place.z && abs dx + abs dy = 1 && not (Sides.works lamps)
      then (
        let side : Sides.side =
          if dx = 0 then if dy < 0 then Up else Down else if dx > 0 then Right else Left
        in
        match (Sides.get lamps side, panels) with
        | No_lamp, _ | Lit, _ :: _ -> ()
        | (Dark | Lit), [] -> View.Builder.set_breaker builder
        | Dark, panels -> draw_panel builder side panels)
      else draw_task builder t viewer (i + 1))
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
    let catches = count_catches viewer.id 0 t.catchers in
    let countdown = countdown t viewer in
    View.Builder.set_status builder stage ~needed ~danger ~seconds_left ~catches ~countdown;
    if smells t viewer then draw_scent builder t viewer;
    (match (stage, viewer.role) with
     | Playing, Human when needed > 0 -> draw_task builder t viewer.pos 0
     | (Playing | Waiting | Watching), _ -> ());
    if needed = 0 && viewer.role = Human
    then point_to builder t viewer t.to_exits
    else (
      let generator = nearest_generator t viewer 0 ~best:(-1) ~least:Level.no_way in
      if generator >= 0
      then point_to builder t viewer (Iarray.get t.generators generator).ways)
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
  | Null ->
    let ({ x; y; _ } : Level.pos) = viewer.pos in
    let place = View.place_in_pattern ~x ~y ~shift:t.shift in
    View.Builder.set_elsewhere canvas.builder ~seed:t.seed ~place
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
