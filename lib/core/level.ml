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

  let places_at t distances steps =
    let place i =
      { x = i mod t.width; y = i / t.width mod t.height; z = i / (t.width * t.height) }
    in
    String.to_seqi distances
    |> Seq.filter (fun (_, other) -> Char.code other = steps)
    |> Seq.map (fun (i, _) -> place i)
    |> List.of_seq
  ;;

  (* Two bytes per cell, in the same order: the steps, or [no_way]. *)
  type ways = string

  let no_way = 0xffff

  (* From the goals, backwards: who could have come to a cell in one step. Large levels have
     many cells, so all of this works on their numbers. *)
  let ways t goals =
    let count = String.length t.tiles in
    let floor_size = t.width * t.height in
    let all = Bytes.make (2 * count) '\255' in
    let queue = Array.make count 0 in
    let first = ref 0
    and last = ref 0 in
    let reach steps cell =
      if Bytes.get_uint16_ne all (2 * cell) = no_way
      then (
        Bytes.set_uint16_ne all (2 * cell) (Int.min steps (no_way - 1));
        queue.(!last) <- cell;
        incr last)
    in
    let is cell tile = cell >= 0 && cell < count && of_char t.tiles.[cell] = tile in
    (* From next to it, on its floor. *)
    let step_onto cell steps =
      let come_from cell =
        match of_char t.tiles.[cell] with
        | Empty | Shelf | Stairs_up | Stairs_down -> reach steps cell
        | Wall | Glass | Generator | Exit | Outside -> ()
      in
      let x = cell mod t.width
      and place = cell mod floor_size in
      if x > 0 then come_from (cell - 1);
      if x < t.width - 1 then come_from (cell + 1);
      if place >= t.width then come_from (cell - t.width);
      if place < floor_size - t.width then come_from (cell + t.width)
    in
    List.iter (fun { x; y; z } -> reach 0 ((((z * t.height) + y) * t.width) + x)) goals;
    while !first < !last do
      let cell = queue.(!first) in
      incr first;
      let steps = Bytes.get_uint16_ne all (2 * cell) + 1 in
      (* Who walks onto a staircase doesn't stay there. *)
      if not (is cell Stairs_up || is cell Stairs_down) then step_onto cell steps;
      if is (cell - floor_size) Stairs_up then step_onto (cell - floor_size) steps;
      if is (cell + floor_size) Stairs_down then step_onto (cell + floor_size) steps
    done;
    Bytes.unsafe_to_string all
  ;;

  let[@zero_alloc] steps t ways ~x ~y ~z =
    if x >= 0 && x < t.width && y >= 0 && y < t.height && z >= 0 && z < t.floors
    then String.get_uint16_ne ways (2 * ((((z * t.height) + y) * t.width) + x))
    else no_way
  ;;

  let find_all t wanted =
    let wanted = to_char wanted
    and all = ref [] in
    for i = String.length t.tiles - 1 downto 0 do
      if t.tiles.[i] = wanted
      then
        all
        := { x = i mod t.width; y = i / t.width mod t.height; z = i / (t.width * t.height) }
           :: !all
    done;
    Iarray.of_list !all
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

  (** Where there is such a tile, floor by floor and row by row. *)
  val find_all : t -> tile -> pos iarray

  (** From each cell to the nearest of some. *)
  type distances

  (** Counts the steps it takes to walk there, without staircases, as far as [up_to], which
      is less than [far]. *)
  val distances : t -> pos list -> up_to:int -> distances

  (** [far] if there is no such cell, or if it is further than was counted. *)
  val distance : t -> distances -> x:int -> y:int -> z:int -> int
  [@@zero_alloc]

  val far : int

  (** Those that are that many steps away. *)
  val places_at : t -> distances -> int -> pos list

  (** The way from each cell to the nearest of some, staircases included. *)
  type ways

  (** The goals can be things that nobody walks on. *)
  val ways : t -> pos list -> ways

  (** How many steps it takes, or [no_way]. On a staircase, it is for someone who stands
      there: walking onto it leads to another floor. *)
  val steps : t -> ways -> x:int -> y:int -> z:int -> int
  [@@zero_alloc]

  val no_way : int
end)

let tile t { x; y; z } = get t ~x ~y ~z

(** Where anybody can go. *)
let walkable = function
  | Empty | Shelf | Stairs_up | Stairs_down -> true
  | Wall | Glass | Generator | Exit | Outside -> false
;;

type move =
  [ `Up
  | `Down
  | `Left
  | `Right
  ]

let next_to pos (move : move) =
  match move with
  | `Up -> { pos with y = pos.y - 1 }
  | `Down -> { pos with y = pos.y + 1 }
  | `Left -> { pos with x = pos.x - 1 }
  | `Right -> { pos with x = pos.x + 1 }
;;

(** Where a player who walks onto this cell ends up. In a generated level, staircases lead to
    the one that goes back. They then stand on it, and have to walk onto it again to take
    it: whoever goes on in the same direction walks off. *)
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
