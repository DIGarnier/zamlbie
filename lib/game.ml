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

  let move level (pos : Level.pos) (move : move) =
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
    let level = Building.generate ~rng rules in
    let spawns = Level.spawns ~rng level (List.length ids) in
    let zombie = if ids = [] then 0 else Random.State.int rng (List.length ids) in
    (* The rules guarantee a spawn per player. *)
    let players =
      List.combine ids spawns
      |> List.mapi (fun i (id, pos) ->
        { id; role = (if i = zombie then Zombie else Human); pos })
    in
    { rules; level; players }
  ;;

  let remove_player t id =
    { t with players = List.filter (fun player -> player.id <> id) t.players }
  ;;

  let step t ~moves =
    (* Where each player comes from, goes to, and is taken by the stairs. *)
    let steps =
      List.map
        (fun player ->
          let target =
            match moves player.id with
            | None -> player.pos
            | Some direction -> move t.level player.pos direction
          in
          (player, target, Level.follow_stairs t.level target))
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
      | Human when Pos_set.mem pos infected || Way_set.mem (player.pos, target) crossed ->
        { player with role = Zombie; pos }
      | Human | Zombie -> { player with pos }
    in
    { t with players = List.map finish steps }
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
      cell with, or have just swapped cells with. *)
  val step : t -> moves:(int -> move option) -> t

  (** Trusts that the level fits the rules and the players the level. For tests. *)
  val make_unsafe : Rules.t -> Level.t -> player list -> t
end)

(** Who has won, if the game is over [elapsed] seconds after it started. *)
let winner t ~elapsed =
  let nobody_is role = not (List.exists (fun player -> player.role = role) t.players) in
  if nobody_is Human
  then Some Zombie
  else if nobody_is Zombie || elapsed >= float (Rules.config t.rules).time_limit
  then Some Human
  else None
;;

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
    | Empty -> Floor
    | Wall | Outside -> Wall
    | Glass -> Glass
    | Stairs_up -> Stairs_up
    | Stairs_down -> Stairs_down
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

  let[@zero_alloc] rec draw_cells ({ visibility; builder } as canvas) level ~from i =
    let i = Visibility.next_unclaimed visibility i in
    if i >= 0
    then (
      let x = Visibility.cell_x visibility i
      and y = Visibility.cell_y visibility i in
      let ({ x = px; y = py; z } : Level.pos) = from in
      let tile = tile_of_cell (Level.get level ~x ~y ~z) in
      View.Builder.add builder ~x:(x - px) ~y:(y - py) tile;
      draw_cells canvas level ~from (i + 1))
  ;;

  let[@zero_alloc] draw_level canvas (config : Game_t.config) level players viewer =
    let radius =
      match viewer.role with
      | Human -> config.human_view_radius
      | Zombie -> config.zombie_view_radius
    in
    let from = viewer.pos in
    Visibility.scan canvas.visibility level ~from ~radius;
    View.Builder.start canvas.builder ~floor:from.z;
    (* On a shared cell players see themselves first, then zombies: the first to
       claim a cell is the one shown. *)
    draw_player canvas ~from viewer;
    draw_players canvas ~from Zombie players;
    draw_players canvas ~from Human players;
    draw_cells canvas level ~from 0
  ;;
end

(** Draws what a player of the game sees on the canvas, where it stays until the next
    drawing. [last_seen_from] is where they were in the last view they got of this game. *)
let[@zero_alloc] draw t canvas ~(last_seen_from : Level.pos or_null) viewer =
  draw_level canvas (Rules.config t.rules) t.level t.players viewer;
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
    draw t canvas ~last_seen_from viewer;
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
  draw_level canvas config level [] viewer;
  View.Builder.finish canvas.builder
;;
