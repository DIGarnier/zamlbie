type role = Game_t.character_type

type player =
  { id : int;
    role : role;
    pos : Level.pos
  }

type t =
  { rules : Rules.t;
    level : Level.t;
    players : player list
  }

module Pos_set = Set.Make (struct
    type t = Level.pos

    let compare = compare
  end)

let make rules level players = { rules; level; players }
let rules t = t.rules
let players t = t.players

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
  make rules level players
;;

let remove_player t id =
  { t with players = List.filter (fun player -> player.id <> id) t.players }
;;

let move level (pos : Level.pos) (move : Game_t.move) =
  let clamp value size = Int.max 0 (Int.min value (size - 1)) in
  let moved =
    match move with
    | `Up -> { pos with y = clamp (pos.y - 1) (Level.height level) }
    | `Down -> { pos with y = clamp (pos.y + 1) (Level.height level) }
    | `Left -> { pos with x = clamp (pos.x - 1) (Level.width level) }
    | `Right -> { pos with x = clamp (pos.x + 1) (Level.width level) }
  in
  if Level.walkable (Level.tile level moved) then moved else pos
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

let winner t ~elapsed =
  let is_human player = player.role = `Human in
  if not (List.exists is_human t.players)
  then Some `Zombie
  else if elapsed >= float (Rules.config t.rules).time_limit
  then Some `Human
  else None
;;

let environment level pos : Game_t.entity_type =
  match Level.tile level pos with
  | Empty -> `Environment `Floor
  | Wall -> `Environment `Wall
  | Glass -> `Environment `Glass
  | Stairs_up -> `Environment `StairsUp
  | Stairs_down -> `Environment `StairsDown
;;

let view_of t visibility viewer =
  let config = Rules.config t.rules in
  let radius =
    match viewer.role with
    | `Human -> config.human_view_radius
    | `Zombie -> config.zombie_view_radius
  in
  let ({ x = px; y = py; z } : Level.pos) = viewer.pos in
  let theme = Theme.get_theme_by_index z in
  Visibility.scan visibility t.level ~from:viewer.pos ~radius;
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
  let zombies, humans = List.partition (fun p -> p.role = `Zombie) t.players in
  let entities = add_player [] viewer in
  let entities = List.fold_left add_player entities zombies in
  let entities = List.fold_left add_player entities humans in
  let width = config.width
  and height = config.height in
  Visibility.fold_unclaimed visibility ~init:entities ~f:(fun entities ~x ~y ->
    let entity_type =
      if x >= 0 && y >= 0 && x < width && y < height
      then environment t.level { x; y; z }
      else `Environment `Wall
    in
    (* Negative, so that they can't be mistaken for players. *)
    let id = -1 - (((y + 1) * (width + 2)) + x + 1) in
    { Game_t.entity_type; id; x = x - px; y = y - py; theme } :: entities)
;;

let view t visibility id =
  List.find_opt (fun player -> player.id = id) t.players
  |> Option.map (view_of t visibility)
;;

let waiting_view rules id =
  let viewer = { id; role = `Human; pos = { x = 0; y = 0; z = 0 } } in
  let t = make rules (Level.empty rules) [ viewer ] in
  view_of t (Visibility.create rules) viewer
;;
