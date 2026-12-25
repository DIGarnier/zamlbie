(** The immutable map of a game: one tile per cell, on every floor. *)

type tile =
  | Empty
  | Wall
  | Glass
  | Stairs_up
  | Stairs_down
  | Outside  (** Anywhere that is not on the map. *)

type pos =
  { x : int;
    y : int;
    z : int
  }

include (struct
  (* One byte per tile, floor by floor and row by row. A string rather than an
     array makes the whole level immutable. *)
  type tiles = string

  type t =
    { width : int;
      height : int;
      floors : int;
      tiles : tiles
    }

  let to_char = function
    | Empty -> '.'
    | Wall -> '#'
    | Glass -> '='
    | Stairs_up -> '<'
    | Stairs_down -> '>'
    | Outside -> ' '
  ;;

  let[@inline] [@zero_alloc] of_char = function
    | '.' -> Empty
    | '#' -> Wall
    | '=' -> Glass
    | '<' -> Stairs_up
    | '>' -> Stairs_down
    | _ -> Outside
  ;;

  let init ~width ~height ~floors f =
    let tiles =
      String.init (width * height * floors) (fun i ->
        to_char (f { x = i mod width; y = i / width mod height; z = i / (width * height) }))
    in
    { width; height; floors; tiles }
  ;;

  let[@inline] [@zero_alloc] get t ~x ~y ~z =
    if x >= 0 && x < t.width && y >= 0 && y < t.height && z >= 0 && z < t.floors
    then of_char t.tiles.[(((z * t.height) + y) * t.width) + x]
    else Outside
  ;;
end :
sig
  type tiles

  type t = private
    { width : int;
      height : int;
      floors : int;
      tiles : tiles
    }

  val init : width:int -> height:int -> floors:int -> (pos -> tile) -> t

  (** Defined everywhere: [Outside] if there is no such cell. *)
  val get : t -> x:int -> y:int -> z:int -> tile
  [@@zero_alloc]
end)

let tile t { x; y; z } = get t ~x ~y ~z

(** Neither walls nor windows can be walked through. *)
let walkable = function
  | Empty | Stairs_up | Stairs_down -> true
  | Wall | Glass | Outside -> false
;;

(** Where a player who ends a tick on this cell is taken. In a generated level,
    staircases lead to a plain empty cell, so nobody lands in a wall or is carried
    on again. *)
let follow_stairs t pos =
  match tile t pos with
  | Stairs_up -> { pos with z = pos.z + 1 }
  | Stairs_down -> { pos with z = pos.z - 1 }
  | Empty | Wall | Glass | Outside -> pos
;;

(** A map without any wall or staircase. *)
let empty rules =
  let { Game_t.width; height; number_of_floor = floors; _ } = Rules.config rules in
  init ~width ~height ~floors (fun _ -> Empty)
;;

open struct
  (* One step of a shuffle: puts one of the cells from the [i]th on, at random, in the
     [i]th place. Doing it for the first few only is enough to draw them. *)
  let draw_nth ~rng cells i =
    let j = Random.State.int_in_range rng ~min:i ~max:(Array.length cells - 1) in
    let cell = cells.(j) in
    cells.(j) <- cells.(i);
    cells.(i) <- cell;
    cell
  ;;
end

(** Always terminates, and leaves at least [max_player_count] empty cells on the
    ground floor; if the map is too crowded it gets fewer walls and staircases than
    asked for. *)
let generate ~rng rules =
  let config = Rules.config rules in
  let { Game_t.width; height; number_of_floor = floors; _ } = config in
  let index { x; y; z } = (((z * height) + y) * width) + x in
  let tiles = Array.make (width * height * floors) Empty in
  (* The cells staircases lead to, which must stay empty. *)
  let landings = Array.make (width * height * floors) false in
  let is_free pos = tiles.(index pos) = Empty && not landings.(index pos) in
  (* How many more ground floor cells can be taken from the players. *)
  let spare = ref ((width * height) - config.max_player_count) in
  let place pos tile =
    let on_ground = pos.z = 0 in
    if is_free pos && ((not on_ground) || !spare > 0)
    then (
      tiles.(index pos) <- tile;
      if on_ground then decr spare;
      true)
    else false
  in
  (* A staircase goes up from (x, y, z) to (x, y, z + 1), next to which another
     goes down from (x, y + 1, z + 1) to (x, y + 1, z). *)
  let place_staircase up =
    let up_landing = { up with z = up.z + 1 }
    and down = { up with y = up.y + 1; z = up.z + 1 }
    and down_landing = { up with y = up.y + 1 } in
    if is_free up_landing && is_free down && is_free down_landing && place up Stairs_up
    then (
      let (_ : bool) = place down Stairs_down in
      landings.(index up_landing) <- true;
      landings.(index down_landing) <- true;
      true)
    else false
  in
  if config.staircases_per_floor > 0
  then (
    (* Every row but the first and last. *)
    let candidates = Array.init (width * (height - 2)) (fun i -> i + width) in
    for z = 0 to floors - 2 do
      let rec go i missing =
        if missing > 0 && i < Array.length candidates
        then (
          let cell = draw_nth ~rng candidates i in
          let placed = place_staircase { x = cell mod width; y = cell / width; z } in
          go (i + 1) (if placed then missing - 1 else missing))
      in
      go 0 config.staircases_per_floor
    done);
  let place_wall ~z =
    let x = Random.State.int rng width
    and y = Random.State.int rng height
    and horizontal = Random.State.bool rng
    and length = Random.State.int rng 4 + 2 in
    let length = Int.min length (if horizontal then width - x else height - y) in
    (* One or two windows, never at the ends of the wall. *)
    let has_windows =
      length > 2 && Random.State.float rng 1. < config.window_probability
    in
    let window () = if has_windows then 1 + Random.State.int rng (length - 2) else -1 in
    let first = window () in
    let second = if Random.State.bool rng then window () else -1 in
    for i = 0 to length - 1 do
      let pos = if horizontal then { x = x + i; y; z } else { x; y = y + i; z } in
      ignore (place pos (if i = first || i = second then Glass else Wall) : bool)
    done
  in
  for z = 0 to floors - 1 do
    for _ = 1 to config.walls_per_floor do
      place_wall ~z
    done
  done;
  init ~width ~height ~floors (fun pos -> tiles.(index pos))
;;

(** [spawns ~rng t n] are [n] distinct empty cells of the ground floor, or as many
    as there are. *)
let spawns ~rng t n =
  let pos i = { x = i mod t.width; y = i / t.width; z = 0 } in
  let is_empty i = tile t (pos i) = Empty in
  let cells = Array.init (t.width * t.height) Fun.id in
  let rec draw i missing =
    if missing = 0 || i = Array.length cells
    then []
    else (
      let cell = draw_nth ~rng cells i in
      if is_empty cell
      then pos cell :: draw (i + 1) (missing - 1)
      else draw (i + 1) missing)
  in
  draw 0 n
;;
