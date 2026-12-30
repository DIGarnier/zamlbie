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
    first_zombies : int;
    catches : int  (** How many humans this player infected. *)
  }

(** From how far zombies hear a generator, until it is loud enough for all of them. *)
type noise =
  | Silence
  | Nearby  (** Someone is next to it. *)
  | On_its_floor  (** Someone pulls a breaker. *)

type generator =
  { place : Level.pos;
    ways : Level.ways;  (** To go there. *)
    repair : Repair.t;  (** How far that is. *)
    noise : noise;  (** What those who repair it make. *)
    loud_for : int  (** The ticks during which it is still heard everywhere. *)
  }

(** Where a human was, and at which tick. *)
type track =
  { from : Level.pos;
    left_at : int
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

(** On a generator or an exit. *)
type flare =
  { target : Level.pos;
    around : Level.distances;  (** How far from it places are. *)
    lights_at : int;  (** The tick when it starts to shine. *)
    ends_at : int;
    closed_until : int  (** For the zombies who were there when it lit. *)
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
    let moved = Level.next_to pos move in
    let can_enter =
      match Level.tile level moved with
      | Exit -> exits_are_open && player.role = Human
      | (Empty | Shelf | Stairs_up | Stairs_down | Wall | Glass | Generator | Outside) as tile ->
        Level.walkable tile
    in
    if can_enter then moved else pos
  ;;

  let is_next_to (a : Level.pos) (b : Level.pos) =
    a.z = b.z && abs (a.x - b.x) + abs (a.y - b.y) = 1
  ;;

  let[@zero_alloc] is_heard { place; noise; loud_for; _ } (by : Level.pos) =
    loud_for > 0
    ||
    match noise with
    | Silence -> false
    | Nearby ->
      place.z = by.z
      && Int.max (abs (place.x - by.x)) (abs (place.y - by.y)) <= Rules.hearing
    | On_its_floor -> place.z = by.z
  ;;

  let[@zero_alloc] squared_distance (a : Level.pos) (b : Level.pos) =
    let dx = a.x - b.x
    and dy = a.y - b.y in
    (dx * dx) + (dy * dy)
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
      daylight : int;
      dawn : int;
      to_dark : Level.distances;
      opened_at : int;
      tracks : track list;
      in_light : (int * int) list;
      lunges : rest list;
      facing : (int * move) list;
      clues : (int * int) list;
      with_flare : int list;
      flares : flare list;
      way_out : Level.distances;
      blinded : (int * int) list;
      stairs_up : Level.pos list;
      stairs_down : Level.pos list;
      ticks : int;
      max_age_of_tracks : int;
      blindness : int;
      flight : int;
      scent_after : int;
      scent_after_opening : int;
      scent_lasts : int;
      max_ticks_in_light : int;
      barricade_work : int;
      heavy : int;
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
    { place;
      ways = Level.ways level [ place ];
      repair = Repair.make (Rules.config rules).repair rng sides;
      noise = Silence;
      loud_for = 0
    }
  ;;

  (* How far places in the light are from where zombies can stand. *)
  let to_dark level from_exits ~daylight =
    let edge = Level.places_at level from_exits (daylight + 1) in
    Level.distances level edge ~up_to:(4 * daylight)
  ;;

  let make_unsafe ?(seed = 0) ?(shift = 0) ?rng ?(have_flares = true) rules level players =
    let rng = Option.value rng ~default:(Random.State.make [| seed |]) in
    let generators =
      Iarray.map
        (make_generator ~rng rules level)
        (Level.find_all level Generator)
    in
    let is_zombie player = player.role = Zombie in
    let exits = Level.find_all level Exit in
    let from_exits =
      Level.distances level (Iarray.to_list exits) ~up_to:(Rules.most_daylight + 1)
    in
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
      from_exits;
      daylight = Rules.daylight;
      dawn = Rules.dawn rules;
      to_dark = to_dark level from_exits ~daylight:Rules.daylight;
      opened_at = 0;
      tracks = [];
      in_light = [];
      lunges = [];
      facing = [];
      clues = [];
      with_flare =
        (if have_flares
         then
           List.filter_map
             (fun player -> if is_zombie player then None else Some player.id)
             players
         else []);
      flares = [];
      way_out = Level.distances level [] ~up_to:0;
      blinded = [];
      stairs_up = Iarray.to_list (Level.find_all level Stairs_up);
      stairs_down = Iarray.to_list (Level.find_all level Stairs_down);
      ticks = 0;
      blindness = Rules.blindness rules;
      flight = Rules.flight rules;
      scent_after = Rules.scent_after rules;
      scent_after_opening = Rules.scent_after_opening rules;
      scent_lasts = Rules.scent_lasts rules;
      max_age_of_tracks = Rules.max_age_of_tracks rules;
      max_ticks_in_light = Rules.max_ticks_in_light rules;
      barricade_work = Rules.barricade_work rules;
      heavy = Rules.heavy rules;
      still_needed = Int.min (Rules.generators_needed rules) (Iarray.length generators);
      elapsed = 0.
    }
  ;;

  (* The best place for a zombie among those that are left: not next to someone. *)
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
    let level = Building.generate ~rng rules in
    let count = List.length ids in
    let zombies =
      let wanted = List.filter (fun id -> List.mem id ids) first_zombies in
      let others = List.filter (fun id -> not (List.mem id wanted)) ids in
      let others = List.map (fun id -> (Random.State.bits rng, id)) others in
      let others = List.map snd (List.sort compare others) in
      List.filteri (fun i _ -> i < Rules.first_zombies rules) (wanted @ others)
    in
    let humans = List.filter (fun id -> not (List.mem id zombies)) ids in
    (* The rules guarantee a spawn per player. Zombies get a choice. *)
    let spawns = Level.spawns ~rng level (count + 8) in
    let taken = List.filteri (fun i _ -> i < List.length humans) spawns
    and others = List.filteri (fun i _ -> i >= List.length humans) spawns in
    (* Zombies don't start together either. *)
    let places =
      List.fold_left
        (fun places _ ->
          let is_free place = not (List.mem place places) in
          far_from (places @ taken) (List.filter is_free others) :: places)
        []
        zombies
    in
    make_unsafe
      ~seed:(Random.State.int rng 65536)
      ~shift:(Random.State.int rng (View.pattern_width * View.pattern_depth))
      ~rng
      rules
      level
      (List.map2 (fun id pos -> { id; role = Human; pos }) humans taken
       @ List.map2 (fun id pos -> { id; role = Zombie; pos }) zombies places)
  ;;

  let remove_player t id =
    { t with players = List.filter (fun player -> player.id <> id) t.players }
  ;;

  let give_flare t id =
    let is_human player = player.id = id && player.role = Human in
    if List.exists is_human t.players && not (List.mem id t.with_flare)
    then { t with with_flare = id :: t.with_flare }
    else t
  ;;

  (* Whether they are at a side with something to do, and which one. *)
  let is_at generator side player =
    player.role = Human
    && player.pos = next_to_generator generator.place side
    && Repair.encoded_task generator.repair side ~id:player.id ~heavy:1
       <> Repair.encode_task No_task
  ;;

  (* Between two generators, they see the first one, and only do things to it. *)
  let sees t generator player =
    let is_there { place; repair; _ } =
      is_next_to player.pos place && not (Repair.works repair)
    in
    match List.find_opt is_there (Iarray.to_list t.generators) with
    | Some first -> first.place = generator.place
    | None -> false
  ;;

  (* What humans at each of its sides do to it, one after the other. *)
  let work t ~acts ~panels generator =
    let work_on generator side =
      let there =
        List.filter
          (fun player -> is_at generator side player && sees t generator player)
          t.players
      in
      (* Two of them pull it together, and it takes as long. *)
      let repair =
        List.filter (fun player -> acts player.id) there
        |> List.fold_left (fun repair { id; _ } -> Repair.start repair side ~id) generator.repair
      in
      let is_there id = List.exists (fun player -> player.id = id) there in
      let repair, noise = Repair.pull repair side ~is_there ~heavy:t.heavy in
      let repair =
        List.fold_left (fun repair panel -> Repair.put repair side panel) repair
        @@ List.filter_map (fun player -> panels player.id) there
      in
      let loud_for =
        match noise with
        | `Noise -> Int.max generator.loud_for (Rules.racket t.rules)
        | `Quiet -> generator.loud_for
      in
      { generator with repair; loud_for }
    in
    List.fold_left work_on generator Sides.all
  ;;

  (* Whoever was at a panel may have walked away, been caught or quit. *)
  let leave_panels t generator =
    let leave generator side =
      if List.exists (is_at generator side) t.players
      then generator
      else (
        match Repair.leave generator.repair side with
        | _, `Quiet -> generator
        | repair, `Noise ->
          { generator with repair; loud_for = Rules.roar t.rules })
    in
    List.fold_left leave generator Sides.all
  ;;

  (* Humans do what they do from where they were [before], and are heard where they are. *)
  let repair ~before t ~acts ~panels generator =
    let quieter = { generator with noise = Silence; loud_for = Int.max 0 (generator.loud_for - 1) } in
    if Repair.works generator.repair || before.still_needed = 0
    then quieter
    else (
      let was = Repair.lamps generator.repair in
      let generator = leave_panels t (work before ~acts ~panels quieter) in
      if Repair.works generator.repair
      then { generator with loud_for = Rules.roar t.rules }
      else if Repair.is_pulled generator.repair
              || (Repair.has_breakers generator.repair && Repair.lamps generator.repair <> was)
      then { generator with noise = On_its_floor }
      else (
        let is_busy =
          List.exists
            (fun player -> List.exists (fun side -> is_at generator side player) Sides.all)
            t.players
        in
        { generator with noise = (if is_busy then Nearby else Silence) }))
  ;;

  let[@zero_alloc] rec find_tick id = function
    | [] -> 0
    | (other, tick) :: _ when Int.equal other id -> tick
    | _ :: others -> find_tick id others
  ;;

  let[@zero_alloc] is_blind t id = find_tick id t.blinded > t.ticks

  (* The zombies who break something there. *)
  let breakers t place =
    let is_there player =
      player.role = Zombie && is_next_to player.pos place && not (is_blind t player.id)
    in
    Int.min max_breakers (List.length (List.filter is_there t.players))
  ;;

  (* Whether what they do is for a breaker. *)
  let has_breaker t player =
    t.still_needed > 0
    && Iarray.exists
         (fun generator ->
           List.exists
             (fun side ->
               is_at generator side player && Repair.has_breaker generator.repair side)
             Sides.all)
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
      let work = work - breakers t shelf.shelf_place in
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
    if t.still_needed > 0
    then Level.far
    else (
      let steps = Level.distance t.level t.from_exits ~x ~y ~z in
      if steps <= t.daylight then steps else Level.far)
  ;;

  let[@zero_alloc] in_daylight t (pos @ local) = from_light t pos < Level.far

  (* It is round, but doesn't go through walls. *)
  let[@zero_alloc] is_around { target; around; _ } level (({ x; y; z } as pos : Level.pos) @ local)
    =
    let radius = Rules.flare_radius in
    pos.z = target.z
    && squared_distance target pos < radius * (radius + 1)
    && Level.distance level around ~x ~y ~z <= Rules.flare_steps
  ;;

  (* Where one has shone stays closed to the zombies it has made blind [until] then. *)
  let[@zero_alloc] rec is_closed_by t (pos @ local) ~until = function
    | [] -> false
    | flare :: flares ->
      (flare.lights_at <= t.ticks
       && (t.ticks < flare.ends_at || flare.closed_until = until)
       && is_around flare t.level pos)
      || is_closed_by t pos ~until flares
  ;;

  let[@zero_alloc] is_closed t (pos @ local) ~until = is_closed_by t pos ~until t.flares

  let[@zero_alloc] in_flare t (pos @ local) = is_closed t pos ~until:(-1)

  let[@zero_alloc] rec is_by_fuse t (pos @ local) = function
    | [] -> false
    | flare :: flares ->
      (t.ticks < flare.lights_at && is_around flare t.level pos) || is_by_fuse t pos flares
  ;;

  (* One is about to light it. *)
  let[@zero_alloc] near_fuse t (pos @ local) = is_by_fuse t pos t.flares

  (* Zombies don't climb, nor go into the light. Those who were there when it came can only
     leave it, as those who take a staircase to where it is day. *)
  let is_staircase t pos =
    match Level.tile t.level pos with
    | Stairs_up | Stairs_down -> true
    | Empty | Shelf | Wall | Glass | Generator | Exit | Outside -> false
  ;;

  let can_stand t player pos =
    let to_dark ({ x; y; z } : Level.pos) = Level.distance t.level t.to_dark ~x ~y ~z in
    let is_closed = is_closed t ~until:(find_tick player.id t.blinded) in
    let steps_out ({ x; y; z } : Level.pos) = Level.distance t.level t.way_out ~x ~y ~z in
    player.role = Human
    || ((not (is_blocked t pos))
        && ((not (in_daylight t pos))
            || is_staircase t pos
            || (in_daylight t player.pos && to_dark pos < to_dark player.pos))
        && ((not (is_closed pos))
            || (is_closed player.pos
                && (steps_out pos < steps_out player.pos || steps_out player.pos = Level.far))))
  ;;

  let[@zero_alloc] rec has_flare_on t place = function
    | [] -> false
    | { target; ends_at; _ } :: flares ->
      (t.ticks < ends_at && target.z = place.Level.z && squared_distance target place = 0)
      || has_flare_on t place flares
  ;;

  (* The best of the two places to throw a flare onto. *)
  let[@zero_alloc] closest_target t ~(from : Level.pos) (best : Level.pos or_null) place
    : Level.pos or_null
    =
    let ({ x; y; z } : Level.pos) = from
    and sight = (Rules.config t.rules).human_view_radius + 1
    and distance = squared_distance from place in
    let is_better =
      match best with
      | Null -> true
      | This best -> distance < squared_distance from best
    in
    if place.z = z
       && distance <= Rules.flare_range * Rules.flare_range
       && 4 * distance <= sight * sight
       && is_better
       && is_straight t.level ~x ~y ~z ~to_x:place.x ~to_y:place.y
       && not (has_flare_on t place t.flares)
    then This place
    else best
  ;;

  let[@zero_alloc] rec closest_generator t ~from best i =
    if i = Iarray.length t.generators
    then best
    else (
      let { place; repair; _ } = Iarray.get t.generators i in
      let best = if Repair.works repair then best else closest_target t ~from best place in
      closest_generator t ~from best (i + 1))
  ;;

  let[@zero_alloc] rec closest_exit t ~from best i =
    if i = Iarray.length t.exits
    then best
    else closest_exit t ~from (closest_target t ~from best (Iarray.get t.exits i)) (i + 1)
  ;;

  (* Where a flare would go from there: only to what humans still need. *)
  let[@zero_alloc] target_from t from =
    if t.still_needed > 0
    then closest_generator t ~from Null 0
    else closest_exit t ~from Null 0
  ;;

  (* Whether a zombie who is not blind is in sight, with nothing in between. *)
  let[@zero_alloc] rec is_threatened t ~(from : Level.pos) = function
    | [] -> false
    | { id; role; pos; _ } :: others ->
      let sight = (Rules.config t.rules).human_view_radius + 1 in
      (role = Zombie
       && pos.z = from.z
       && 4 * squared_distance from pos <= sight * sight
       && (not (is_blind t id))
       && is_straight t.level ~x:from.x ~y:from.y ~z:from.z ~to_x:pos.x ~to_y:pos.y)
      || is_threatened t ~from others
  ;;

  (* Who throws their flare: when there is nothing else to do from where they are. Repairs can
     wait for zombies to be driven away. *)
  let throwers t ~acts =
    let is_busy player =
      if t.still_needed > 0
         && Iarray.exists
              (fun generator ->
                sees t generator player
                && List.exists (fun side -> is_at generator side player) Sides.all)
              t.generators
      then not (is_threatened t ~from:player.pos t.players)
      else
        Iarray.exists
          (fun { shelf_place; state } ->
            state = Standing
            && (player.pos = shelf_place || is_next_to player.pos shelf_place))
          t.shelves
    in
    List.filter
      (fun player ->
        player.role = Human
        && acts player.id
        && List.mem player.id t.with_flare
        && (not (is_busy player))
        && match target_from t player.pos with Null -> false | This _ -> true)
      t.players
  ;;

  let throw_flare t player =
    match target_from t player.pos with
    (* Someone was faster. *)
    | Null -> t
    | This target ->
      let lights_at = t.ticks + Rules.fuse t.rules in
      let flare =
        { target;
          around = Level.distances t.level [ target ] ~up_to:Rules.flare_steps;
          lights_at;
          ends_at = lights_at + Rules.flare_lasts t.rules;
          closed_until = lights_at + t.blindness
        }
      in
      { t with
        flares = flare :: t.flares;
        with_flare = List.filter (fun id -> id <> player.id) t.with_flare
      }
  ;;

  (* Once everyone is where they go. *)
  let way_out t flares =
    let lit = List.filter (fun flare -> flare.lights_at <= t.ticks) flares in
    let is_out pos =
      match Level.tile t.level pos with
      | Empty | Shelf -> not (List.exists (fun flare -> is_around flare t.level pos) lit)
      | Stairs_up | Stairs_down | Wall | Glass | Generator | Exit | Outside -> false
    in
    let nearby { target; _ } =
      let reach = Rules.flare_radius + 1 in
      let row dy =
        List.init ((2 * reach) + 1) (fun i ->
          { target with x = target.x - reach + i; y = target.y - reach + dy })
      in
      List.filter is_out (List.concat (List.init ((2 * reach) + 1) row))
    in
    Level.distances t.level (List.concat_map nearby lit) ~up_to:(Level.far - 1)
  ;;

  let light_flares t =
    let lit = List.filter (fun flare -> flare.lights_at = t.ticks) t.flares in
    let until = t.ticks + t.blindness in
    let is_caught { role; pos; _ } =
      role = Zombie && List.exists (fun flare -> is_around flare t.level pos) lit
    in
    let caught = List.filter is_caught t.players in
    let flares = List.filter (fun flare -> flare.closed_until > t.ticks) t.flares in
    let is_same = lit = [] && List.compare_lengths flares t.flares = 0 in
    { t with
      blinded =
        List.map (fun player -> (player.id, until)) caught
        @ List.filter (fun (_, until) -> until > t.ticks) t.blinded;
      flares;
      way_out = (if is_same then t.way_out else way_out t flares)
    }
  ;;

  (* The light goes further and further. *)
  let let_day_come t =
    if t.still_needed > 0
    then t
    else (
      let steps = (t.ticks - t.opened_at) / t.dawn in
      let daylight = Int.min Rules.most_daylight (Rules.daylight + steps) in
      if daylight = t.daylight
      then t
      else { t with daylight; to_dark = to_dark t.level t.from_exits ~daylight })
  ;;

  let[@zero_alloc] is_fleeing t id =
    find_tick id t.blinded - t.ticks > t.blindness - t.flight
  ;;

  (* Where a zombie who has just been blinded goes: out of the light, then as far from it as
     they can. They don't find staircases. *)
  let flee t player =
    let rng = Random.State.make [| t.seed; t.ticks; player.id |] in
    let until = find_tick player.id t.blinded in
    let from = List.find_opt (fun flare -> flare.closed_until = until) t.flares in
    let far pos =
      Option.fold from ~none:0 ~some:(fun flare -> squared_distance flare.target pos)
    in
    let ways =
      List.filter_map
        (fun direction ->
          let pos = Level.next_to player.pos direction in
          match Level.tile t.level pos with
          | (Empty | Shelf) when can_stand t player pos -> Some (direction, far pos)
          | Empty | Shelf | Stairs_up | Stairs_down | Wall | Glass | Generator | Exit | Outside
            -> None)
        [ `Up; `Down; `Left; `Right ]
    in
    let further = List.filter (fun (_, distance) -> distance > far player.pos) ways in
    let ways = if is_closed t player.pos ~until || further = [] then ways else further in
    if ways = []
    then None
    else Some (fst (List.nth ways (Random.State.int rng (List.length ways))))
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

  (* Zombies whom the light of the day reaches walk out of it, even if nobody leads them. *)
  let leave_day t player ~asked =
    let leads_out direction =
      let pos = Level.next_to player.pos direction in
      Level.walkable (Level.tile t.level pos) && can_stand t player pos
    in
    match asked with
    | Some direction when leads_out direction -> asked
    | Some _ | None ->
      (match List.find_opt leads_out [ `Up; `Down; `Left; `Right ] with
       | None -> asked
       | Some _ as direction -> direction)
  ;;

  let step ?(acts = fun _ -> false) ?(panels = fun _ -> None) t ~moves ~elapsed =
    let before = t in
    (* Asking a second time could give another answer. *)
    let ids = List.map (fun player -> player.id) t.players in
    let acting = List.filter acts ids
    and changed = List.map (fun id -> (id, panels id)) ids in
    let acts id = List.mem id acting
    and panels id = List.assoc id changed in
    let throwers = throwers t ~acts in
    let acts id = acts id && not (List.exists (fun player -> player.id = id) throwers) in
    let t = drop_shelves (List.fold_left throw_flare t throwers) ~acts in
    let exits_are_open = t.still_needed = 0 in
    let go_to player target =
      (* Staircases don't take those who just stand there. *)
      let arrival = if target = player.pos then target else Level.follow_stairs t.level target in
      if can_stand t player arrival
      then { who = player; target; arrival; through = None }
      else { who = player; target = player.pos; arrival = player.pos; through = None }
    in
    let walk player direction =
      go_to player (move t.level ~exits_are_open player direction)
    in
    let direction player =
      let asked = moves player.id in
      if is_fleeing t player.id
      then flee t player
      else if player.role = Zombie && in_daylight t player.pos
      then leave_day t player ~asked
      else asked
    in
    let directions = List.map (fun player -> (player, direction player)) t.players in
    let plan (player, direction) =
      let lunges =
        player.role = Zombie
        && acts player.id
        && not (is_resting t player.id || is_blind t player.id)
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
        (fun (infected, crossed) ({ who; target; arrival; through } as step) ->
          match who.role with
          | Zombie when is_blind t who.id -> (infected, crossed)
          | Zombie ->
            (* The first cell is on the way, if a staircase takes them from it. *)
            let infected = Pos_set.add target (Pos_set.add arrival infected) in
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
             && (Pos_set.mem pos infected || Pos_set.mem target infected
                 || Way_set.mem (player.pos, target) crossed) ->
        { player with role = Zombie; pos }
      | Human | Zombie -> { player with pos }
    in
    let moved = List.map finish steps in
    let catchers =
      List.map2
        (fun step after ->
          let touches zombie =
            let is_met pos =
              zombie.arrival = pos || zombie.target = pos || zombie.through = Some pos
            in
            zombie.who.role = Zombie
            && (not (is_blind t zombie.who.id))
            && (is_met step.arrival || is_met step.target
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
    let with_flare =
      let is_human id = List.exists (fun p -> p.id = id && p.role = Human) players in
      List.filter is_human t.with_flare
    in
    let oldest = t.ticks - t.max_age_of_tracks in
    let is_recent i track = i < max_tracks && track.left_at > oldest in
    let t =
      { t with
        players;
        escaped = List.map (fun player -> player.id) escaped @ t.escaped;
        catchers = List.concat (t.catchers :: catchers);
        in_light;
        lunges;
        facing;
        with_flare;
        tracks = List.filteri is_recent (left_behind @ t.tracks);
        ticks = t.ticks + 1;
        elapsed
      }
      |> light_flares
    in
    let generators = Iarray.map (repair ~before t ~acts ~panels) t.generators in
    let count generators =
      Iarray.fold_left (fun n g -> if Repair.works g.repair then n + 1 else n) 0 generators
    in
    let repaired = count generators - count t.generators in
    let still_needed = Int.max 0 (t.still_needed - repaired) in
    { t with
      generators;
      clues = clues t generators;
      shelves = Iarray.map (break t) t.shelves;
      still_needed;
      opened_at = (if t.still_needed > 0 then t.ticks else t.opened_at)
    }
    |> let_day_come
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
      from_exits : Level.distances;  (** As far as the light of the day can come. *)
      daylight : int;  (** How many steps from an exit it comes, once they are open. *)
      dawn : int;  (** How many ticks it takes to come a step further. *)
      to_dark : Level.distances;  (** From where there is light. *)
      opened_at : int;  (** The tick when the exits did. *)
      tracks : track list;  (** The last ones first. *)
      in_light : (int * int) list;
          (** For how many ticks some humans have been in the light. *)
      lunges : rest list;  (** Only of those who can't lunge yet. *)
      facing : (int * move) list;  (** Where zombies last went, or tried to. *)
      clues : (int * int) list;
          (** When each zombie last had a human close to them, or heard one, or became one. *)
      with_flare : int list;  (** The humans who still have theirs. *)
      flares : flare list;
          (** Those that shine or are about to, or that some zombies are blind from. *)
      way_out : Level.distances;  (** From the light of all flares, where one has shone too. *)
      blinded : (int * int) list;  (** The zombies who were too close, until which tick. *)
      stairs_up : Level.pos list;
      stairs_down : Level.pos list;
      ticks : int;  (** Since the start. *)
      max_age_of_tracks : int;  (** In ticks. *)
      blindness : int;
      flight : int;
      scent_after : int;
      scent_after_opening : int;
      scent_lasts : int;
      max_ticks_in_light : int;
      barricade_work : int;  (** What it takes to break a shelf that fell. *)
      heavy : int;  (** For how many ticks a breaker must be pulled. *)
      still_needed : int;  (** The generators to repair before the exits open. *)
      elapsed : float  (** Seconds since the start. *)
    }

  (** Generates a level, puts the players on it and picks the first zombie, among
      [first_zombies], the first ones first, for as many as there are. One player alone
      is a human. *)
  val start : ?first_zombies:int list -> rng:Random.State.t -> Rules.t -> int list -> t

  val remove_player : t -> int -> t

  (** If they are a human, and don't have one. *)
  val give_flare : t -> int -> t

  (** One tick, [elapsed] seconds after the start: every player makes their move, if they
      have one. A staircase takes those who walk onto it to the other end, where they stand
      on the one that goes back until they walk onto it again.
      The zombies infect the humans they share a cell with, or have just swapped cells with.
      The other humans get out if they are on an exit, or repair the generators next to them.
      Once the exits are open, there is daylight near them: humans in it are safe, and zombies
      can't go there.

      Shelves fall next to humans who want to [act], before all that. A
      zombie who does lunges: they go two cells in the direction they move or last moved, and
      infect who is on the way as well. They need some rest before they can again. In the end,
      zombies weaken the barricades next to them. Humans who stay in the light count as out
      after a while.

      Humans next to a generator who [act] start to pull the breaker on their side, instead
      of a shelf. It flips after a while, unless they leave. If it isn't one that had to be,
      every zombie hears it. If there are panels, the one in front of them is as they say. Each
      that is left half done changes, and every zombie hears that too.

      Humans who [act] with nothing else to do throw their flare onto the closest generator
      that doesn't work, if it is straight ahead and close enough, or onto the closest exit
      once they are open. After a while it shines, and keeps the zombies who are not there yet
      out of its light. Those who are there are blind for longer than that: they run away from
      it at first, can't come back in that time, and harm nobody. *)
  val step
    :  ?acts:(int -> bool)
    -> ?panels:(int -> Panel.t option)
    -> t
    -> moves:(int -> move option)
    -> elapsed:float
    -> t

  val in_daylight : t -> Level.pos @ local -> bool
  [@@zero_alloc]

  val in_flare : t -> Level.pos @ local -> bool
  [@@zero_alloc]

  (** A flare will soon shine there. *)
  val near_fuse : t -> Level.pos @ local -> bool
  [@@zero_alloc]

  (** What a human who stands there would throw a flare onto. *)
  val target_from : t -> Level.pos -> Level.pos or_null
  [@@zero_alloc]

  (** Whether a zombie who can see is in sight from there, with nothing in between. *)
  val is_threatened : t -> from:Level.pos -> player list -> bool
  [@@zero_alloc]

  val is_blind : t -> int -> bool
  [@@zero_alloc]

  (** Whether they have just been blinded, and only run away. *)
  val is_fleeing : t -> int -> bool
  [@@zero_alloc]

  (** Whether zombies can't go there because of a flare, among whom those who are blind
      [until] a tick. *)
  val is_closed : t -> Level.pos @ local -> until:int -> bool
  [@@zero_alloc]

  (** What a list tells of a player, or 0. *)
  val find_tick : int -> (int * int) list -> int
  [@@zero_alloc]

  (** Trusts that the level fits the rules and the players the level. Generators are drawn
      with [rng], or else from the seed. Humans have flares unless told otherwise. *)
  val make_unsafe
    :  ?seed:int
    -> ?shift:int
    -> ?rng:Random.State.t
    -> ?have_flares:bool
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
  let first, infected = List.partition is_first (List.filter is_zombie t.players) in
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
    first_zombies = List.length first;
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
    builder = View.Builder.create ()
  }
;;

open struct
  let[@zero_alloc] tile_of_player t = function
    | { role = Human; _ } -> View.Human
    | { role = Zombie; id; _ } -> if is_blind t id then View.Blind_zombie else View.Zombie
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

  let[@zero_alloc] draw_player { visibility; builder } t ~(from : Level.pos) player =
    let ({ x; y; z } : Level.pos) = player.pos in
    if z = from.z && Visibility.occupy visibility ~x ~y
    then
      View.Builder.add builder ~x:(x - from.x) ~y:(y - from.y) (tile_of_player t player)
  ;;

  let[@zero_alloc] rec draw_players canvas t ~from role = function
    | [] -> ()
    | player :: players ->
      if player.role == role then draw_player canvas t ~from player;
      draw_players canvas t ~from role players
  ;;

  let[@zero_alloc] is_at (pos : Level.pos) ~x ~y ~z = pos.x = x && pos.y = y && pos.z = z

  let[@zero_alloc] rec lamps generators ~x ~y ~z i =
    if i = Iarray.length generators
    then Sides.none
    else (
      let generator = Iarray.get generators i in
      if is_at generator.place ~x ~y ~z
      then Repair.lamps generator.repair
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

  let[@zero_alloc] draw_cell t builder ~(from : Level.pos) ~until ~x ~y =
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
    | Empty when is_closed t (stack_ { x; y; z }) ~until ->
      View.Builder.add builder ~x:dx ~y:dy Flare_light
    | Empty when near_fuse t (stack_ { x; y; z }) ->
      View.Builder.add builder ~x:dx ~y:dy Fuse_light
    | tile -> View.Builder.add builder ~x:dx ~y:dy (tile_of_cell tile)
  ;;

  (* The freshest come first. They don't show on what isn't just the floor. *)
  let[@zero_alloc] rec draw_tracks
    { visibility; builder } t ~(from : Level.pos) ~until ~max_age
    = function
    | [] -> ()
    | { from = { x; y; z } as place; left_at } :: tracks ->
      if z = from.z
         && Level.get t.level ~x ~y ~z = Empty
         && (not (in_daylight t place || is_closed t place ~until || near_fuse t place))
         && Visibility.claim visibility ~x ~y
      then (
        let age = Int.min (max_age - 1) (t.ticks - 1 - left_at) in
        let freshness = View.freshest - (age * View.freshest / max_age) in
        View.Builder.add_tracks builder ~x:(x - from.x) ~y:(y - from.y) ~freshness);
      draw_tracks { visibility; builder } t ~from ~until ~max_age tracks
  ;;

  let[@zero_alloc] rec draw_cells ({ visibility; builder } as canvas) t ~from ~until i =
    let i = Visibility.next_unclaimed visibility i in
    if i >= 0
    then (
      let x = Visibility.cell_x visibility i
      and y = Visibility.cell_y visibility i in
      draw_cell t builder ~from ~until ~x ~y;
      draw_cells canvas t ~from ~until (i + 1))
  ;;

  let[@zero_alloc] draw_level canvas t viewer =
    let config = Rules.config t.rules in
    (* Until when flares have closed places to them, if they are blind. *)
    let until = if is_blind t viewer.id then find_tick viewer.id t.blinded else -1 in
    let radius =
      match viewer.role with
      | Human -> config.human_view_radius
      | Zombie when is_fleeing t viewer.id -> Rules.blind_view_radius
      | Zombie when is_blind t viewer.id ->
        let last = t.blindness - t.flight in
        let left = until - t.ticks in
        let least = Rules.blind_view_radius in
        least + (Int.max 0 (config.zombie_view_radius - least) * (last - left) / last)
      | Zombie -> config.zombie_view_radius
    in
    let from = viewer.pos in
    Visibility.scan canvas.visibility t.level ~from ~radius;
    View.Builder.start canvas.builder ~floor:from.z;
    let _ : bool = Visibility.claim canvas.visibility ~x:from.x ~y:from.y in
    draw_cell t canvas.builder ~from ~until ~x:from.x ~y:from.y;
    if viewer.role = Zombie
    then draw_tracks canvas t ~from ~until ~max_age:t.max_age_of_tracks t.tracks;
    draw_cells canvas t ~from ~until 0;
    (* People hide nothing. On a shared cell players see themselves first, then zombies: the
       first to occupy a cell is the one shown. *)
    draw_player canvas t ~from viewer;
    draw_players canvas t ~from Zombie t.players;
    draw_players canvas t ~from Human t.players
  ;;

  (* Humans hear their heart when a zombie is near, even behind a wall. *)
  let[@zero_alloc] rec danger t (from : Level.pos) players worst =
    match players with
    | [] -> worst
    | { role = Human; _ } :: players -> danger t from players worst
    | { id; _ } :: players when is_blind t id -> danger t from players worst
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
      danger t from players (Int.max worst level)
  ;;

  let[@zero_alloc] scent_after t =
    if t.still_needed = 0 then t.scent_after_opening else t.scent_after
  ;;

  let[@zero_alloc] is_lost t viewer =
    match viewer.role with
    | Human -> false
    | Zombie -> t.ticks - find_tick viewer.id t.clues >= scent_after t
  ;;

  (* For a while each time they have been lost for that long. *)
  let[@zero_alloc] smells t viewer =
    is_lost t viewer
    && (t.ticks - find_tick viewer.id t.clues) mod scent_after t < t.scent_lasts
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

  (* The smell comes and goes, but not the staircase it comes by. *)
  let[@zero_alloc] draw_stairs builder t viewer =
    let from = viewer.pos in
    let show (place : Level.pos or_null) =
      match place with
      | Null -> ()
      | This { x; y; z } ->
        let x = x - from.x
        and y = y - from.y in
        if z = from.z && abs x <= View.max_offset && abs y <= View.max_offset
        then View.Builder.set_stairs builder ~x ~y
    in
    match closest_human ~from Null t.players with
    | Null -> ()
    | This { z; _ } ->
      if z > from.z
      then show (closest ~from Null t.stairs_up)
      else if z < from.z
      then show (closest ~from Null t.stairs_down)
  ;;

  (* The nearest generator that a zombie hears, or -1. [least] is how far it is. *)
  let[@zero_alloc] rec nearest_noise t viewer i ~best ~least =
    if i = Iarray.length t.generators
    then best
    else (
      let generator = Iarray.get t.generators i in
      let ({ x; y; z } : Level.pos) = viewer.pos in
      let steps = Level.steps t.level generator.ways ~x ~y ~z in
      if is_heard generator viewer.pos && steps < least
      then nearest_noise t viewer (i + 1) ~best:i ~least:steps
      else nearest_noise t viewer (i + 1) ~best ~least)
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
      | Empty | Shelf | Generator | Exit -> Level.steps level ways ~x ~y ~z
      | Stairs_up -> Level.steps level ways ~x ~y ~z:(z + 1)
      | Stairs_down -> Level.steps level ways ~x ~y ~z:(z - 1)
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
        (* A staircase is only worth it if it is shorter. *)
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
      then View.Builder.set_noise builder !way ~dx:!first_dx ~dy:!first_dy
      else View.Builder.set_noise builder !way ~dx:step_x ~dy:step_y)
  ;;

  let[@zero_alloc] rec count_catches id count = function
    | [] -> count
    | catcher :: catchers ->
      count_catches id (if Int.equal catcher id then count + 1 else count) catchers
  ;;

  let[@zero_alloc] rec ticks_of_rest t id = function
    | [] -> 0
    | { lunger; ready_at } :: _ when Int.equal lunger id -> ready_at - t.ticks
    | _ :: others -> ticks_of_rest t id others
  ;;

  (* How many seconds before they count as out, see again or can lunge again, rounded up. *)
  let[@zero_alloc] countdown t viewer =
    let ticks =
      match viewer.role with
      | Zombie when is_blind t viewer.id -> find_tick viewer.id t.blinded - t.ticks
      | Zombie -> ticks_of_rest t viewer.id t.lunges
      | Human ->
        if in_daylight t viewer.pos
        then t.max_ticks_in_light - find_tick viewer.id t.in_light
        else 0
    in
    Float.to_int (Float.ceil (float ticks *. (Rules.config t.rules).tick_delta))
  ;;

  (* Between two generators, it is about the first that doesn't work. *)
  let[@zero_alloc] rec draw_task builder t ({ id; pos = viewer; _ } as player) i =
    if i < Iarray.length t.generators
    then (
      let { place; repair; _ } = Iarray.get t.generators i in
      let dx = viewer.x - place.x
      and dy = viewer.y - place.y in
      if viewer.z = place.z && abs dx + abs dy = 1 && not (Repair.works repair)
      then (
        let side : Sides.side =
          if dx < 0 then Left else if dx > 0 then Right else if dy < 0 then Up else Down
        in
        View.Builder.set_task builder (Repair.encoded_task repair side ~id ~heavy:t.heavy))
      else draw_task builder t player (i + 1))
  ;;

  let[@zero_alloc] flare_of t viewer : View.flare =
    if not (List.memq viewer.id t.with_flare)
    then No_flare
    else (
      match target_from t viewer.pos with
      | Null -> Kept
      | This _ -> if is_threatened t ~from:viewer.pos t.players then Urgent else In_range)
  ;;

  let[@zero_alloc] draw_status builder t viewer (stage : View.stage) =
    let needed = t.still_needed in
    let danger =
      match viewer.role with
      | Human when not (in_daylight t viewer.pos) -> danger t viewer.pos t.players 0
      | Human | Zombie -> 0
    in
    let time_limit = (Rules.config t.rules).time_limit in
    let seconds_left = time_limit - Float.to_int t.elapsed in
    let catches = count_catches viewer.id 0 t.catchers in
    let countdown = countdown t viewer in
    View.Builder.set_status builder stage ~needed ~danger ~seconds_left ~catches ~countdown;
    View.Builder.set_flare builder (flare_of t viewer);
    if smells t viewer then draw_scent builder t viewer;
    if is_lost t viewer then draw_stairs builder t viewer;
    (match (stage, viewer.role) with
     | Playing, Human when needed > 0 -> draw_task builder t viewer 0
     | (Playing | Watching), _ -> ());
    match viewer.role with
    (* Finding the way is their game. *)
    | Human -> ()
    | Zombie ->
      let generator = nearest_noise t viewer 0 ~best:(-1) ~least:Level.no_way in
      if generator >= 0
      then point_to builder t viewer (Iarray.get t.generators generator).ways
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
