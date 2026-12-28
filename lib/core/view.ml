(** What a player sees at one moment, packed the way it is sent to them. *)

type tile =
  | Floor
  | Wall
  | Glass
  | Stairs_up
  | Stairs_down
  | Human
  | Zombie
  | Generator of { lamps : Sides.t }  (** It works when all of them are lit. *)
  | Exit_closed
  | Exit_open
  | Shelf  (** Standing: it can be walked past, and a human can make it fall. *)
  | Barricade of { planks : int }
  (** A shelf that fell, which only humans can climb. It has from 1 to [View.planks] left,
      until zombies have broken it. *)
  | Daylight  (** The floor near an open exit, where humans are safe. *)
  | Tracks of { freshness : int }
  (** The floor where a human walked, which only zombies can tell. From 1 to
      [View.freshest]. *)

(** How many planks a barricade has at first. *)
let planks = 3

(** How fresh the tracks are that a human has just left. *)
let freshest = 3

(** What the player is doing. *)
type stage =
  | Playing
  | Watching  (** They got out, and see what someone who is still inside sees. *)

(** How to go to what the player is after: on this floor, or by a staircase first. *)
type way =
  | Straight
  | By_stairs_up
  | By_stairs_down

(** A sixth of what is around the player, towards one of the edges of the screen. *)
type arc =
  | Left
  | Right
  | Up_left
  | Up_right
  | Down_left
  | Down_right

(** Which one a place is in, from how many cells away it is. *)
let[@zero_alloc] arc_towards ~dx ~dy =
  (* A third of a turn for the sides, on a screen where cells are 6 by 4 pixels. *)
  if 15 * abs dy <= 13 * abs dx
  then if dx < 0 then Left else Right
  else (
    match (dy < 0, dx < 0) with
    | true, true -> Up_left
    | true, false -> Up_right
    | false, true -> Down_left
    | false, false -> Down_right)
;;

(** What a human can do to the generator next to them. *)
type task = Repair.task =
  | No_task
  | Breaker of Repair.pull
  | Panel of Panel.t

(** What the player knows besides what they see. *)
type status =
  { stage : stage;
    needed : int;  (** Generators to repair before the exits open. *)
    danger : int;  (** From 0 to [max_danger], as zombies come closer to a human. *)
    noise : (way * int * int) option;
    (** Which way a zombie hears noise, as the direction of a step: both numbers are from -1
        to 1. It is the start of the shortest way there, and not through walls. *)
    scent : (way * arc) option;
    (** Where a lost zombie smells the nearest human, through walls. If it is on another floor
        it is where the staircase is. *)
    stairs : (int * int) option;
    (** The staircase that takes a lost zombie closer to that human, from where they are. Only
        if it is close enough to show, and for as long as they are lost. *)
    seconds_left : int;  (** Before the time is up. *)
    under : tile;  (** What the player stands on, where the view shows the player. *)
    catches : int;  (** How many humans they have infected in this game. *)
    countdown : int;
    (** For a human in the daylight, how many seconds before they count as out. For a zombie,
        how many before they can lunge again. 0 for the others. *)
    task : task
  }

let max_danger = 3

(** Lights and stains are the same every so many cells, on both axes. *)
let pattern_width = 12
let pattern_depth = 10

(** Where something is in the pattern, as a number, given its place on the map moved by some
    [shift]. If the shift is secret, and random up to the size of the pattern, this tells
    nothing about the place. For two players to compare theirs only tells how far they are
    from each other modulo that size. *)
let[@zero_alloc] place_in_pattern ~x ~y ~shift =
  let[@inline] wrap i size = ((i mod size) + size) mod size in
  let shift_x = shift mod pattern_width
  and shift_y = shift / pattern_width in
  (wrap (y + shift_y) pattern_depth * pattern_width) + wrap (x + shift_x) pattern_width
;;

(** Where the player is, compared to the last view they were sent. They are never told where
    on the map they are. *)
type motion =
  | Moved of
      { dx : int;
        dy : int
      }
  (** By so many cells, and maybe to another floor. It is where their moves took them:
      nowhere if a wall was in the way, and further than a cell if they missed some views. *)
  | Elsewhere of
      { seed : int;
        place : int
      }
      (** Anywhere: it is the first view of a game. To decorate it, there is the seed of the
          game, of 16 bits, which everyone gets, and the place of the player in the pattern. *)

(** The furthest a cell can be from the player, along each axis. It is what the client
    can show: sending more would only help those who cheat. *)
let max_offset = 10

include (struct
  (* The floor, the motion as two signed 16 bit numbers, and the status: a byte for each of
     the stage, what is needed, the danger and the noise, then the time as 16 bits, and a byte
     for each of what is under the player, their catches, their countdown and the scent. The
     task is in 4 bytes, and the staircase to take in two signed ones. Then 3 bytes per visible cell: its position relative to the player, as
     two signed bytes, and its tile. Then the same for everyone who stands on one, starting
     with the player. *)
  type t = string

  let at_stage = 5
  let at_needed = 6
  let at_danger = 7
  let at_noise = 8
  let at_seconds = 9
  let at_under = 11
  let at_catches = 12
  let at_countdown = 13
  let at_scent = 14
  let at_task = 15
  let at_stairs = 19
  let header = 21
  let cell_size = 3
  let shelf = 10
  let tracks = shelf + planks
  let generator = tracks + freshest + 1

  let[@zero_alloc] int_of_tile = function
    | Floor -> 0
    | Wall -> 1
    | Glass -> 2
    | Stairs_up -> 3
    | Stairs_down -> 4
    | Human -> 5
    | Zombie -> 6
    | Exit_closed -> 7
    | Exit_open -> 8
    | Daylight -> 9
    | Generator { lamps } -> generator + Sides.to_int lamps
    | Shelf -> shelf
    | Barricade { planks } -> shelf + planks
    | Tracks { freshness } -> tracks + freshness
  ;;

  let tile_of_int = function
    | 0 -> Some Floor
    | 1 -> Some Wall
    | 2 -> Some Glass
    | 3 -> Some Stairs_up
    | 4 -> Some Stairs_down
    | 5 -> Some Human
    | 6 -> Some Zombie
    | 7 -> Some Exit_closed
    | 8 -> Some Exit_open
    | 9 -> Some Daylight
    | i when i = shelf -> Some Shelf
    | i when i > shelf && i <= shelf + planks -> Some (Barricade { planks = i - shelf })
    | i when i > tracks && i <= tracks + freshest ->
      Some (Tracks { freshness = i - tracks })
    | i -> Option.map (fun lamps -> Generator { lamps }) (Sides.of_int (i - generator))
  ;;

  let[@zero_alloc] int_of_stage = function
    | Playing -> 0
    | Watching -> 1
  ;;

  let stage_of_int = function
    | 0 -> Some Playing
    | 1 -> Some Watching
    | _ -> None
  ;;

  (* 0 is no noise. Those that follow are 9 directions for each way, one of which goes
     nowhere and is never used. *)
  let[@zero_alloc] int_of_noise way ~dx ~dy =
    let way =
      match way with
      | Straight -> 0
      | By_stairs_up -> 1
      | By_stairs_down -> 2
    in
    1 + (9 * way) + (3 * (dy + 1)) + dx + 1
  ;;

  (* [None] if it is not valid. *)
  let noise_of_int i =
    let way =
      match (i - 1) / 9 with
      | 0 -> Some Straight
      | 1 -> Some By_stairs_up
      | 2 -> Some By_stairs_down
      | _ -> None
    in
    let direction = (i - 1) mod 9 in
    match way with
    | _ when i = 0 -> Some None
    | Some way when direction <> 4 ->
      Some (Some (way, (direction mod 3) - 1, (direction / 3) - 1))
    | Some _ | None -> None
  ;;

  let[@zero_alloc] int_of_arc = function
    | Left -> 0
    | Right -> 1
    | Up_left -> 2
    | Up_right -> 3
    | Down_left -> 4
    | Down_right -> 5
  ;;

  (* 0 is no scent. Those that follow are the 6 arcs for each way. *)
  let[@zero_alloc] int_of_scent way arc =
    let way =
      match way with
      | Straight -> 0
      | By_stairs_up -> 1
      | By_stairs_down -> 2
    in
    1 + (6 * way) + int_of_arc arc
  ;;

  (* [None] if it is not valid. *)
  let scent_of_int =
    let arcs = [ Left; Right; Up_left; Up_right; Down_left; Down_right ] in
    let all =
      List.concat_map
        (fun way -> List.map (fun arc -> Some (way, arc)) arcs)
        [ Straight; By_stairs_up; By_stairs_down ]
    in
    List.nth_opt (None :: all)
  ;;

  let task t =
    Repair.decode_task
      ((String.get_uint16_be t at_task lsl 16) lor String.get_uint16_be t (at_task + 2))
  ;;

  (* Nobody has to be told about the one they are on: this is for none. *)
  let stairs t =
    match (String.get_int8 t at_stairs, String.get_int8 t (at_stairs + 1)) with
    | 0, 0 -> None
    | x, y -> Some (x, y)
  ;;

  let[@inline] is_near ~x ~y =
    let[@inline] fits i = i >= -max_offset && i <= max_offset in
    fits x && fits y
  ;;

  let to_string t = t

  let places = pattern_width * pattern_depth

  (* From here on, the first number stands for [Elsewhere] and the place. The seed is the
     second. *)
  let elsewhere = -32768
  let last_elsewhere = elsewhere + 255

  let motion t =
    let dx = String.get_int16_be t 1
    and dy = String.get_int16_be t 3 in
    if dx <= last_elsewhere
    then Elsewhere { seed = String.get_uint16_be t 3; place = dx - elsewhere }
    else Moved { dx; dy }
  ;;

  let of_string s =
    let cells = (String.length s - header) / cell_size in
    let is_valid i = Option.is_some (tile_of_int (Char.code s.[header + (i * cell_size) + 2])) in
    if String.length s >= header
       && String.length s = header + (cells * cell_size)
       && (let dx = String.get_int16_be s 1 in
           dx > last_elsewhere || dx < elsewhere + places)
       && Option.is_some (stage_of_int (Char.code s.[at_stage]))
       && Char.code s.[at_danger] <= max_danger
       && Option.is_some (noise_of_int (Char.code s.[at_noise]))
       && Option.is_some (scent_of_int (Char.code s.[at_scent]))
       && Option.is_some (task s)
       && Option.fold (stairs s) ~none:true ~some:(fun (x, y) -> is_near ~x ~y)
       && Option.is_some (tile_of_int (Char.code s.[at_under]))
       && Seq.for_all is_valid (Seq.init cells Fun.id)
    then Some s
    else None
  ;;

  let floor t = Char.code t.[0]

  let status t =
    let byte at = Char.code t.[at] in
    { stage = Option.get (stage_of_int (byte at_stage));
      needed = byte at_needed;
      danger = byte at_danger;
      noise = Option.get (noise_of_int (byte at_noise));
      scent = Option.get (scent_of_int (byte at_scent));
      stairs = stairs t;
      seconds_left = String.get_uint16_be t at_seconds;
      under = Option.get (tile_of_int (byte at_under));
      catches = byte at_catches;
      countdown = byte at_countdown;
      task = Option.get (task t)
    }
  ;;

  let iter t ~f =
    for i = 0 to ((String.length t - header) / cell_size) - 1 do
      let at = header + (i * cell_size) in
      let tile = Option.get (tile_of_int (Char.code t.[at + 2])) in
      f ~x:(String.get_int8 t at) ~y:(String.get_int8 t (at + 1)) tile
    done
  ;;

  module Builder = struct
    type t =
      { bytes : Bytes.t;
        (* Where the next cell goes. *)
        mutable at : int
      }

    let headroom = 8

    let create ~max_cells =
      { bytes = Bytes.create (headroom + header + (max_cells * cell_size)); at = headroom }
    ;;

    let[@zero_alloc] start t ~floor =
      Bytes.set t.bytes headroom (Char.unsafe_chr (floor land 255));
      Bytes.set_int16_be t.bytes (headroom + 1) elsewhere;
      Bytes.set_uint16_be t.bytes (headroom + 3) 0;
      Bytes.fill t.bytes (headroom + at_stage) (header - at_stage) '\000';
      t.at <- headroom + header
    ;;

    let[@zero_alloc] set_byte t at value ~max =
      if value < 0 || value > max then invalid_arg "View.Builder.set_byte";
      Bytes.set t.bytes (headroom + at) (Char.unsafe_chr value)
    ;;

    let[@zero_alloc] set_status t stage ~needed ~danger ~seconds_left ~catches ~countdown =
      set_byte t at_countdown (Int.min 255 countdown) ~max:255;
      set_byte t at_catches (Int.min 255 catches) ~max:255;
      set_byte t at_stage (int_of_stage stage) ~max:255;
      set_byte t at_needed needed ~max:255;
      set_byte t at_danger danger ~max:max_danger;
      let seconds_left = Int.max 0 (Int.min 65535 seconds_left) in
      Bytes.set_uint16_be t.bytes (headroom + at_seconds) seconds_left
    ;;

    let[@zero_alloc] set_noise t way ~dx ~dy =
      if abs dx > 1 || abs dy > 1 || (dx = 0 && dy = 0)
      then invalid_arg "View.Builder.set_noise";
      set_byte t at_noise (int_of_noise way ~dx ~dy) ~max:255
    ;;

    let[@zero_alloc] set_scent t way ~dx ~dy =
      set_byte t at_scent (int_of_scent way (arc_towards ~dx ~dy)) ~max:255
    ;;

    let[@zero_alloc] set_stairs t ~x ~y =
      if not (is_near ~x ~y) then invalid_arg "View.Builder.set_stairs";
      Bytes.set_int8 t.bytes (headroom + at_stairs) x;
      Bytes.set_int8 t.bytes (headroom + at_stairs + 1) y
    ;;

    let[@zero_alloc] set_task t i =
      Bytes.set_uint16_be t.bytes (headroom + at_task) (i lsr 16);
      Bytes.set_uint16_be t.bytes (headroom + at_task + 2) (i land 0xffff)
    ;;


    let[@zero_alloc] set_elsewhere t ~seed ~place =
      if seed < 0 || seed > 65535 || place < 0 || place >= places
      then invalid_arg "View.Builder.set_elsewhere";
      Bytes.set_int16_be t.bytes (headroom + 1) (elsewhere + place);
      Bytes.set_uint16_be t.bytes (headroom + 3) seed
    ;;

    let[@zero_alloc] set_moved t ~dx ~dy =
      if dx <= last_elsewhere || dx > 32767 || dy < -32768 || dy > 32767
      then invalid_arg "View.Builder.set_moved";
      Bytes.set_int16_be t.bytes (headroom + 1) dx;
      Bytes.set_int16_be t.bytes (headroom + 3) dy
    ;;

    (* Where the last cell went is where the player is. *)
    let[@zero_alloc] take_as_under t =
      if t.at < headroom + header + cell_size then invalid_arg "View.Builder.take_as_under";
      t.at <- t.at - cell_size;
      Bytes.set t.bytes (headroom + at_under) (Bytes.get t.bytes (t.at + 2))
    ;;

    let[@zero_alloc] add_byte t ~x ~y tile =
      if not (is_near ~x ~y) then invalid_arg "View.Builder.add";
      let at = t.at in
      Bytes.set t.bytes at (Char.unsafe_chr (x land 255));
      Bytes.set t.bytes (at + 1) (Char.unsafe_chr (y land 255));
      Bytes.set t.bytes (at + 2) (Char.unsafe_chr tile);
      t.at <- at + cell_size
    ;;

    let[@zero_alloc] add t ~x ~y tile = add_byte t ~x ~y (int_of_tile tile)

    let[@zero_alloc] add_barricade t ~x ~y ~planks:left =
      if left < 1 || left > planks then invalid_arg "View.Builder.add_barricade";
      add_byte t ~x ~y (shelf + left)
    ;;

    let[@zero_alloc] add_tracks t ~x ~y ~freshness =
      if freshness < 1 || freshness > freshest then invalid_arg "View.Builder.add_tracks";
      add_byte t ~x ~y (tracks + freshness)
    ;;

    let[@zero_alloc] add_generator t ~x ~y ~lamps =
      add_byte t ~x ~y (generator + Sides.to_int lamps)
    ;;

    let[@zero_alloc] length t = t.at - headroom
    let[@zero_alloc] bytes t = t.bytes
    let finish t = Bytes.sub_string t.bytes headroom (length t)
  end
end :
sig
  type t : immutable_data

  (** The floor the player is on. *)
  val floor : t -> int

  val motion : t -> motion
  val status : t -> status

  (** Goes through the visible cells, with positions relative to the player, then through
      those with someone again, for who it is. The cell of the player only comes for them:
      what is under them is in the status. *)
  val iter : t -> f:(x:int -> y:int -> tile -> unit) -> unit

  val to_string : t -> string

  (** [None] if this is not a view. *)
  val of_string : string -> t option

  (** Makes views one after the other in the same buffer. *)
  module Builder : sig
    type view := t
    type t

    val create : max_cells:int -> t

    (** Unless set, the motion is [Elsewhere] with only zeros, the status is to play on the
        floor with no time left, and there is no noise, no scent, no stairs and no task. *)
    val start : t -> floor:int -> unit [@@zero_alloc]

    val set_elsewhere : t -> seed:int -> place:int -> unit [@@zero_alloc]
    val set_moved : t -> dx:int -> dy:int -> unit [@@zero_alloc]

    val set_status
      :  t
      -> stage
      -> needed:int
      -> danger:int
      -> seconds_left:int
      -> catches:int
      -> countdown:int
      -> unit
    [@@zero_alloc]

    val set_noise : t -> way -> dx:int -> dy:int -> unit [@@zero_alloc]

    (** From how many cells away it comes. *)
    val set_scent : t -> way -> dx:int -> dy:int -> unit [@@zero_alloc]

    (** Up to {!max_offset} cells away. There, right under the player, it is the same as
        none. *)
    val set_stairs : t -> x:int -> y:int -> unit [@@zero_alloc]

    (** The task, as encoded by {!Repair}. *)
    val set_task : t -> int -> unit [@@zero_alloc]

    val add : t -> x:int -> y:int -> tile -> unit [@@zero_alloc]

    (** The same as adding a [Generator], without having to make one. *)
    val add_generator : t -> x:int -> y:int -> lamps:Sides.t -> unit [@@zero_alloc]

    (** The same for a [Barricade]. *)
    val add_barricade : t -> x:int -> y:int -> planks:int -> unit [@@zero_alloc]

    (** The same for [Tracks]. *)
    val add_tracks : t -> x:int -> y:int -> freshness:int -> unit [@@zero_alloc]

    (** Takes the cell that was just added away: its tile is what is under the player. *)
    val take_as_under : t -> unit [@@zero_alloc]

    val finish : t -> view

    (** To send a view without making a copy of it: it is in [bytes], from [headroom] on.
        What is before is for those who send it to put their headers. *)
    val bytes : t -> Bytes.t [@@zero_alloc]

    val headroom : int
    val length : t -> int [@@zero_alloc]
  end
end)
