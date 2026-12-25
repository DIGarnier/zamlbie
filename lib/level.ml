type tile =
  | Empty
  | Wall
  | Glass
  | Stairs_up
  | Stairs_down

type pos =
  { x : int;
    y : int;
    z : int
  }

(* Tiles are stored one per byte, floor by floor and row by row. A string
   rather than an array makes the whole level immutable. *)
type t =
  { width : int;
    height : int;
    floors : int;
    tiles : string
  }

let width t = t.width
let height t = t.height
let floors t = t.floors

let to_char = function
  | Empty -> '.'
  | Wall -> '#'
  | Glass -> '='
  | Stairs_up -> '<'
  | Stairs_down -> '>'
;;

let[@inline] [@zero_alloc] of_char = function
  | '#' -> Wall
  | '=' -> Glass
  | '<' -> Stairs_up
  | '>' -> Stairs_down
  | _ -> Empty
;;

let[@inline] [@zero_alloc] index t ~x ~y ~z = (((z * t.height) + y) * t.width) + x
let[@inline] [@zero_alloc] get t index = of_char t.tiles.[index]
let[@inline] tile t { x; y; z } = get t (index t ~x ~y ~z)

let walkable = function
  | Empty | Stairs_up | Stairs_down -> true
  | Wall | Glass -> false
;;

let follow_stairs t pos =
  match tile t pos with
  | Stairs_up -> { pos with z = pos.z + 1 }
  | Stairs_down -> { pos with z = pos.z - 1 }
  | Empty | Wall | Glass -> pos
;;

let empty rules =
  let config = Rules.config rules in
  let { Game_t.width; height; number_of_floor = floors; _ } = config in
  { width; height; floors; tiles = String.make (width * height * floors) (to_char Empty) }
;;

let shuffle ~rng cells =
  for i = Array.length cells - 1 downto 1 do
    let j = Random.State.int rng (i + 1) in
    let cell = cells.(i) in
    cells.(i) <- cells.(j);
    cells.(j) <- cell
  done
;;

let generate ~rng rules =
  let config = Rules.config rules in
  let ({ width; height; floors; _ } as t) = empty rules in
  let tiles = Bytes.of_string t.tiles in
  (* The cells staircases lead to, which must stay empty. *)
  let landings = Bytes.make (Bytes.length tiles) '\000' in
  let is_free i = Bytes.get tiles i = to_char Empty && Bytes.get landings i = '\000' in
  (* How many more ground floor cells can be taken from the players. *)
  let spare = ref ((width * height) - config.max_player_count) in
  let place i tile =
    let on_ground = i < width * height in
    if is_free i && ((not on_ground) || !spare > 0)
    then (
      Bytes.set tiles i (to_char tile);
      if on_ground then decr spare;
      true)
    else false
  in
  (* A staircase goes up from (x, y, z) to (x, y, z + 1), next to which another
     goes down from (x, y + 1, z + 1) to (x, y + 1, z). *)
  let place_staircase ~z x y =
    let up = index t ~x ~y ~z
    and up_landing = index t ~x ~y ~z:(z + 1)
    and down = index t ~x ~y:(y + 1) ~z:(z + 1)
    and down_landing = index t ~x ~y:(y + 1) ~z in
    if is_free up_landing && is_free down && is_free down_landing && place up Stairs_up
    then (
      let (_ : bool) = place down Stairs_down in
      Bytes.set landings up_landing '\001';
      Bytes.set landings down_landing '\001';
      true)
    else false
  in
  if config.staircases_per_floor > 0
  then (
    (* Every row but the first and last, in random order. *)
    let candidates = Array.init (width * (height - 2)) (fun i -> i + width) in
    for z = 0 to floors - 2 do
      shuffle ~rng candidates;
      let rec go i missing =
        if missing > 0 && i < Array.length candidates
        then (
          let cell = candidates.(i) in
          let placed = place_staircase ~z (cell mod width) (cell / width) in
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
      let x, y = if horizontal then (x + i, y) else (x, y + i) in
      let tile = if i = first || i = second then Glass else Wall in
      ignore (place (index t ~x ~y ~z) tile : bool)
    done
  in
  for z = 0 to floors - 1 do
    for _ = 1 to config.walls_per_floor do
      place_wall ~z
    done
  done;
  { t with tiles = Bytes.unsafe_to_string tiles }
;;

let spawns ~rng t n =
  let cells =
    Seq.init (t.width * t.height) Fun.id
    |> Seq.filter (fun i -> get t i = Empty)
    |> Array.of_seq
  in
  shuffle ~rng cells;
  Array.to_seq cells
  |> Seq.take n
  |> Seq.map (fun i -> { x = i mod t.width; y = i / t.width; z = 0 })
  |> List.of_seq
;;
