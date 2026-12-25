(** The rules of a running game, with neither I/O nor clocks: a [t] is an immutable
    value and every function here returns a new one. *)

type role = Game_t.character_type

type player =
  { id : int;
    role : role;
    pos : Level.pos
  }

open struct
  module Pos_set = Set.Make (struct
      type t = Level.pos

      let compare = compare
    end)

  let move level (pos : Level.pos) (move : Game_t.move) =
    let moved =
      match move with
      | `Up -> { pos with y = pos.y - 1 }
      | `Down -> { pos with y = pos.y + 1 }
      | `Left -> { pos with x = pos.x - 1 }
      | `Right -> { pos with x = pos.x + 1 }
    in
    if Level.walkable (Level.tile level moved) then moved else pos
  ;;
end

include (struct
  type t =
    { rules : Rules.t;
      level : Level.t;
      players : player list
    }

  let make_unsafe rules level players = { rules; level; players }

  let start ~rng rules ids =
    let level = Level.generate ~rng rules in
    let spawns = Level.spawns ~rng level (List.length ids) in
    let zombie = if ids = [] then 0 else Random.State.int rng (List.length ids) in
    (* The rules guarantee a spawn per player. *)
    let players =
      List.combine ids spawns
      |> List.mapi (fun i (id, pos) ->
        { id; role = (if i = zombie then `Zombie else `Human); pos })
    in
    { rules; level; players }
  ;;

  let remove_player t id =
    { t with players = List.filter (fun player -> player.id <> id) t.players }
  ;;

  let step t ~moves =
    let players =
      List.map
        (fun player ->
          let pos =
            match moves player.id with
            | None -> player.pos
            | Some direction -> move t.level player.pos direction
          in
          { player with pos = Level.follow_stairs t.level pos })
        t.players
    in
    let infected =
      List.fold_left
        (fun cells player ->
          match player.role with
          | `Zombie -> Pos_set.add player.pos cells
          | `Human -> cells)
        Pos_set.empty
        players
    in
    let infect player =
      match player.role with
      | `Human when Pos_set.mem player.pos infected -> { player with role = `Zombie }
      | `Human | `Zombie -> player
    in
    { t with players = List.map infect players }
  ;;
end :
sig
  (** Players have distinct ids and stand on walkable cells. *)
  type t = private
    { rules : Rules.t;
      level : Level.t;
      players : player list
    }

  (** Generates a level, puts the players on it and picks the first zombie among
      them. *)
  val start : rng:Random.State.t -> Rules.t -> int list -> t

  val remove_player : t -> int -> t

  (** One tick: every player makes their move, if they have one, then takes the
      staircase they stand on. Finally the zombies infect the humans they share a
      cell with. *)
  val step : t -> moves:(int -> Game_t.move option) -> t

  (** Trusts that the level fits the rules and the players the level. For tests. *)
  val make_unsafe : Rules.t -> Level.t -> player list -> t
end)

(** Who has won, if the game is over [elapsed] seconds after it started. *)
let winner t ~elapsed =
  let is_human player = player.role = `Human in
  if not (List.exists is_human t.players)
  then Some `Zombie
  else if elapsed >= float (Rules.config t.rules).time_limit
  then Some `Human
  else None
;;

open struct
  let environment level ~x ~y ~z : Game_t.entity_type =
    match Level.get level ~x ~y ~z with
    | Empty -> `Environment `Floor
    | Wall | Outside -> `Environment `Wall
    | Glass -> `Environment `Glass
    | Stairs_up -> `Environment `StairsUp
    | Stairs_down -> `Environment `StairsDown
  ;;

  let view_of level players rules visibility viewer =
    let config = Rules.config rules in
    let radius =
      match viewer.role with
      | `Human -> config.human_view_radius
      | `Zombie -> config.zombie_view_radius
    in
    let ({ x = px; y = py; z } : Level.pos) = viewer.pos in
    let theme = Theme.get_theme_by_index z in
    Visibility.scan visibility level ~from:viewer.pos ~radius;
    let add_player entities player =
      let ({ x; y; _ } : Level.pos) = player.pos in
      if player.pos.z = z && Visibility.claim visibility ~x ~y
      then
        { Game_t.entity_type = `Player player.role;
          id = player.id;
          x = x - px;
          y = y - py;
          theme
        }
        :: entities
      else entities
    in
    (* On a shared cell players see themselves first, then zombies: the first to
       claim a cell is the one shown. *)
    let zombies, humans = List.partition (fun p -> p.role = `Zombie) players in
    let entities = add_player [] viewer in
    let entities = List.fold_left add_player entities zombies in
    let entities = List.fold_left add_player entities humans in
    Visibility.fold_unclaimed visibility ~init:entities ~f:(fun entities ~x ~y ->
      let entity_type = environment level ~x ~y ~z in
      (* Negative, so that they can't be mistaken for players. *)
      let id = -1 - (((y + 1) * (level.width + 2)) + x + 1) in
      { Game_t.entity_type; id; x = x - px; y = y - py; theme } :: entities)
  ;;
end

(** What the given player sees, with coordinates relative to them: exactly one
    entity per visible cell. [None] if they are not in the game. *)
let view t visibility id =
  List.find_opt (fun player -> player.id = id) t.players
  |> Option.map (view_of t.level t.players t.rules visibility)
;;

(** What a player sees while waiting for the game to start. *)
let waiting_view rules id =
  let viewer = { id; role = `Human; pos = { x = 0; y = 0; z = 0 } } in
  view_of (Level.empty rules) [ viewer ] rules (Visibility.create rules) viewer
;;
