(** The immutable map of a game: one tile per cell, on every floor. *)

type tile =
  | Empty
  | Wall
  | Glass
  | Stairs_up
  | Stairs_down
  | Generator  (** Humans repair them, from the cells next to them. *)
  | Shelf  (** Anybody can walk past it, until a human makes it fall, see {!Game}. *)
  | Exit  (** Closed until enough generators work, see {!Game}. *)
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
    | Generator -> 'G'
    | Shelf -> 'S'
    | Exit -> 'E'
    | Outside -> ' '
  ;;

  let[@inline] [@zero_alloc] of_char = function
    | '.' -> Empty
    | '#' -> Wall
    | '=' -> Glass
    | '<' -> Stairs_up
    | '>' -> Stairs_down
    | 'G' -> Generator
    | 'S' -> Shelf
    | 'E' -> Exit
    | _ -> Outside
  ;;

  let init ~width ~height ~floors f =
    let tiles =
      String.init (width * height * floors) (fun i ->
        to_char (f { x = i mod width; y = i / width mod height; z = i / (width * height) }))
    in
    { width; height; floors; tiles }
  ;;

  (* One byte per cell, in the same order: the steps, or [far]. *)
  type distances = string

  let far = 255

  let distances t starts ~up_to =
    let all = Bytes.make (String.length t.tiles) (Char.chr far) in
    let at { x; y; z } = (((z * t.height) + y) * t.width) + x in
    let sides { x; y; z } =
      [ { x = x - 1; y; z }; { x = x + 1; y; z }; { x; y = y - 1; z }; { x; y = y + 1; z } ]
    in
    let is_new { x; y; z } =
      x >= 0 && x < t.width && y >= 0 && y < t.height
      && Bytes.get all (at { x; y; z }) = Char.chr far
      &&
      match of_char t.tiles.[at { x; y; z }] with
      | Empty | Shelf | Stairs_up | Stairs_down -> true
      | Wall | Glass | Generator | Exit | Outside -> false
    in
    let rec spread places steps =
      List.iter (fun place -> Bytes.set all (at place) (Char.chr steps)) places;
      if places <> [] && steps < up_to
      then
        spread
          (List.sort_uniq compare (List.filter is_new (List.concat_map sides places)))
          (steps + 1)
    in
    spread starts 0;
    Bytes.unsafe_to_string all
  ;;

  let[@zero_alloc] distance t distances ~x ~y ~z =
    if x >= 0 && x < t.width && y >= 0 && y < t.height && z >= 0 && z < t.floors
    then Char.code distances.[(((z * t.height) + y) * t.width) + x]
    else far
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

  (** From each cell to the nearest of some. *)
  type distances

  (** Counts the steps it takes to walk there, without staircases, as far as [up_to], which
      is less than [far]. *)
  val distances : t -> pos list -> up_to:int -> distances

  (** [far] if there is no such cell, or if it is further than was counted. *)
  val distance : t -> distances -> x:int -> y:int -> z:int -> int
  [@@zero_alloc]

  val far : int
end)

let tile t { x; y; z } = get t ~x ~y ~z

(** Where anybody can go. *)
let walkable = function
  | Empty | Shelf | Stairs_up | Stairs_down -> true
  | Wall | Glass | Generator | Exit | Outside -> false
;;

(** Where there is such a tile. *)
let find_all t wanted =
  let all = ref [] in
  for z = t.floors - 1 downto 0 do
    for y = t.height - 1 downto 0 do
      for x = t.width - 1 downto 0 do
        if get t ~x ~y ~z = wanted then all := { x; y; z } :: !all
      done
    done
  done;
  Iarray.of_list !all
;;

(** Where a player who ends a tick on this cell is taken. In a generated level,
    staircases lead to a plain empty cell, so nobody lands in a wall or is carried
    on again. *)
let follow_stairs t pos =
  match tile t pos with
  | Stairs_up -> { pos with z = pos.z + 1 }
  | Stairs_down -> { pos with z = pos.z - 1 }
  | Empty | Shelf | Wall | Glass | Generator | Exit | Outside -> pos
;;

(** A map without any wall or staircase. *)
let empty rules =
  let { Game_t.width; height; number_of_floor = floors; _ } = Rules.config rules in
  init ~width ~height ~floors (fun _ -> Empty)
;;

(** One step of a shuffle: puts one of the cells from the [i]th on, at random, in the
    [i]th place. Doing it for the first few only is enough to draw them. *)
let draw_nth ~rng cells i =
  let j = Random.State.int_in_range rng ~min:i ~max:(Array.length cells - 1) in
  let cell = cells.(j) in
  cells.(j) <- cells.(i);
  cells.(i) <- cell;
  cell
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
