(** What a player sees at one moment, packed the way it is sent to them. *)

type tile =
  | Floor
  | Wall
  | Glass
  | Stairs_up
  | Stairs_down
  | Human
  | Zombie
  | Blind_zombie  (** One who was too close to a flare: they harm nobody for now. *)
  | Generator of { lamps : Sides.t }  (** It works when all of them are lit. *)
  | Exit_closed
  | Exit_open
  | Shelf  (** Standing: it can be walked past, and a human can make it fall. *)
  | Barricade of { planks : int }
  (** A shelf that fell, which only humans can climb. It has from 1 to [View.planks] left,
      until zombies have broken it. *)
  | Daylight  (** The floor near an open exit, where humans are safe. *)
  | Fuse_light  (** Where a flare is about to shine. *)
  | Flare_light  (** Where one does. Zombies can't come in. *)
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

(** The one that each human starts with. *)
type flare =
  | No_flare
  | Kept
  | In_range  (** There is something to throw it onto. *)
  | Urgent  (** And zombies in sight: it comes before repairs. *)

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
        how many before they see again or can lunge again. 0 for the others. *)
    flare : flare;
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
  (* Cells and tiles are numbers in there. *)

  let side = (2 * max_offset) + 1
  let cells = side * side

  let[@inline] [@zero_alloc] cell ~x ~y = ((y + max_offset) * side) + x + max_offset
  let[@inline] x_of_cell i = (i mod side) - max_offset
  let[@inline] y_of_cell i = (i / side) - max_offset
  let middle = cell ~x:0 ~y:0

  let[@inline] [@zero_alloc] is_near ~x ~y =
    let[@inline] fits i = i >= -max_offset && i <= max_offset in
    fits x && fits y
  ;;

  (* The first three are nearly everywhere, and those that follow are from the most to the
     least frequent. *)
  let unseen = 0
  let floor = 1
  let wall = 2
  let rare = 3
  let shelf = 11
  let tracks = shelf + planks
  let generator = tracks + freshest + 1

  (* People are not among them. *)
  let[@zero_alloc] int_of_tile = function
    | Floor -> floor
    | Wall -> wall
    | Glass -> rare
    | Flare_light -> 4
    | Fuse_light -> 5
    | Daylight -> 6
    | Stairs_up -> 7
    | Stairs_down -> 8
    | Exit_closed -> 9
    | Exit_open -> 10
    | Shelf -> shelf
    | Barricade { planks } -> shelf + planks
    | Tracks { freshness } -> tracks + freshness
    | Generator { lamps } -> generator + Sides.to_int lamps
    | Human | Zombie | Blind_zombie -> invalid_arg "View.int_of_tile"
  ;;

  let tile_of_int = function
    | 1 -> Some Floor
    | 2 -> Some Wall
    | 3 -> Some Glass
    | 4 -> Some Flare_light
    | 5 -> Some Fuse_light
    | 6 -> Some Daylight
    | 7 -> Some Stairs_up
    | 8 -> Some Stairs_down
    | 9 -> Some Exit_closed
    | 10 -> Some Exit_open
    | i when i = shelf -> Some Shelf
    | i when i > shelf && i <= shelf + planks -> Some (Barricade { planks = i - shelf })
    | i when i > tracks && i <= tracks + freshest -> Some (Tracks { freshness = i - tracks })
    | i -> Option.map (fun lamps -> Generator { lamps }) (Sides.of_int (i - generator))
  ;;

  let[@zero_alloc] int_of_way = function
    | Straight -> 0
    | By_stairs_up -> 1
    | By_stairs_down -> 2
  ;;

  (* 0 is no noise. Those that follow are 9 directions for each way, one of which goes
     nowhere and is never used. *)
  let[@zero_alloc] int_of_noise way ~dx ~dy =
    1 + (9 * int_of_way way) + (3 * (dy + 1)) + dx + 1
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
  let[@zero_alloc] int_of_scent way arc = 1 + (6 * int_of_way way) + int_of_arc arc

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

  let[@zero_alloc] int_of_flare = function
    | No_flare -> 0
    | Kept -> 1
    | In_range -> 2
    | Urgent -> 3
  ;;

  let flare_of_int = List.nth_opt [ No_flare; Kept; In_range; Urgent ]

  (* Of someone. A zombie has the first bit, and a blind one both. *)
  let human = 0
  let zombie = 1
  let blind_zombie = 3

  (* A view while it is made or read. *)
  type draft =
    { mutable on_floor : int;
      mutable is_elsewhere : bool;
      (* How far they moved, or the place and the seed. *)
      mutable first : int;
      mutable second : int;
      mutable is_watching : bool;
      mutable needed : int;
      mutable danger : int;
      mutable seconds_left : int;
      mutable catches : int;
      mutable countdown : int;
      mutable flare : int;
      mutable noise : int;
      mutable scent : int;
      (* The cell where they are. In the middle, there are none. *)
      mutable stairs : int;
      mutable task : int;
      (* The tile of each cell, row by row, after [margin] that are never seen. *)
      ground : Bytes.t;
      (* The cell of each, times 4, and who they are. *)
      people : Bytes.t;
      mutable count : int
    }

  (* For all cells to have one before and one above. *)
  let margin = side + 1

  let[@inline] [@zero_alloc] get draft i = Char.code (Bytes.get draft.ground (margin + i))

  let[@inline] [@zero_alloc] set draft i tile =
    Bytes.set draft.ground (margin + i) (Char.unsafe_chr (tile land 255))
  ;;

  (* What goes through a draft in the order of the format, to write it or to read it. *)
  module Format (Bits : Bits.S) : sig
    val transfer : Bits.t -> draft -> unit [@@zero_alloc]
  end = struct
    let[@zero_alloc] signed bits value = Bits.bits bits ~count:16 (value + 32768) - 32768

    (* Players mostly stay where they are, or move by a cell. *)
    let[@zero_alloc] motion bits draft =
      let { first = dx; second = dy; is_elsewhere; _ } = draft in
      let kind =
        if is_elsewhere
        then 3
        else (
          match abs dx + abs dy with
          | 0 -> 0
          | 1 -> 1
          | _ -> 2)
      in
      let kind = Bits.number bits kind in
      draft.is_elsewhere <- kind = 3;
      match kind with
      | 0 ->
        draft.first <- 0;
        draft.second <- 0
      | 1 ->
        let is_across = Bits.bool bits (dx <> 0) in
        let step = if Bits.bool bits (dx + dy > 0) then 1 else -1 in
        draft.first <- (if is_across then step else 0);
        draft.second <- (if is_across then 0 else step)
      | 2 ->
        draft.first <- signed bits dx;
        draft.second <- signed bits dy
      | _ ->
        draft.first <- Bits.bits bits ~count:7 dx;
        draft.second <- Bits.bits bits ~count:16 dy
    ;;

    (* Each takes a bit when there is nothing to tell. *)
    let[@zero_alloc] status bits draft =
      draft.is_watching <- Bits.bool bits draft.is_watching;
      draft.needed <- Bits.number bits draft.needed;
      draft.danger <- Bits.number bits draft.danger;
      draft.seconds_left <- Bits.bits bits ~count:16 draft.seconds_left;
      draft.catches <- Bits.number bits draft.catches;
      draft.countdown <- Bits.number bits draft.countdown;
      draft.flare <- Bits.number bits draft.flare;
      draft.noise <- Bits.number bits draft.noise;
      draft.scent <- Bits.number bits draft.scent;
      draft.stairs
      <- (if Bits.bool bits (draft.stairs <> middle)
          then Bits.bits bits ~count:9 draft.stairs
          else middle);
      draft.task
      <- (if Bits.bool bits (draft.task <> 0)
          then (
            let high = Bits.bits bits ~count:16 (draft.task lsr 16) in
            (high lsl 16) lor Bits.bits bits ~count:16 (draft.task land 0xffff))
          else 0)
    ;;

    (* What a cell should be, given those before it: walls and what is hidden make straight
       edges. What is rare is not next to the same. A row starts next to the end of the one
       above it, which is simpler and makes no difference. *)
    let[@inline] [@zero_alloc] guess ~left ~above ~corner =
      let guess = if above = corner then left else if left = corner then above else left in
      if guess < rare then guess else floor
    ;;

    let[@inline] [@zero_alloc] guess_at draft i =
      guess
        ~left:(get draft (i - 1))
        ~above:(get draft (i - side))
        ~corner:(get draft (i - side - 1))
    ;;

    (* From [i] on, given the cells next to it. *)
    let[@zero_alloc] rec first_bad_guess draft i ~left ~corner =
      if i = cells
      then i
      else (
        let tile = get draft i
        and above = get draft (i - side) in
        if tile = guess ~left ~above ~corner
        then first_bad_guess draft (i + 1) ~left:tile ~corner:above
        else i)
    ;;

    let[@zero_alloc] count_good_guesses draft i =
      let left = get draft (i - 1)
      and corner = get draft (i - side - 1) in
      first_bad_guess draft i ~left ~corner - i
    ;;

    (* How many guesses in a row are good, then what the next one is instead, and so on. *)
    let[@zero_alloc] rec ground bits draft i =
      let good = if Bits.is_writing then count_good_guesses draft i else 0 in
      let good = Bits.number bits good in
      let wrong = Int.min cells (i + good) in
      if not Bits.is_writing
      then
        for i = i to wrong - 1 do
          set draft i (guess_at draft i)
        done;
      if wrong < cells
      then (
        let tile = get draft wrong
        and guess = guess_at draft wrong in
        let tile =
          if Bits.bool bits (tile >= rare)
          then rare + Bits.number bits (Int.max 0 (tile - rare))
          else (
            (* One of the two others. *)
            let is_second = Bits.bool bits (tile = (guess + 2) mod rare) in
            (guess + if is_second then 2 else 1) mod rare)
        in
        set draft wrong tile;
        if wrong + 1 < cells then ground bits draft (wrong + 1))
    ;;

    (* The first one is usually the player, in the middle. *)
    let[@zero_alloc] rec people bits draft i =
      if Bits.bool bits (i < draft.count)
      then (
        let known = if i < draft.count then Bytes.get_uint16_ne draft.people (2 * i) else 0 in
        let who =
          if not (Bits.bool bits (known land 1 = 1))
          then human
          else if Bits.bool bits (known land 2 = 2)
          then blind_zombie
          else zombie
        in
        let cell =
          if Bits.bool bits (known / 4 <> middle)
          then Bits.bits bits ~count:9 (known / 4)
          else middle
        in
        Bytes.set_uint16_ne draft.people (2 * i) ((4 * cell) + who);
        draft.count <- Int.max draft.count (i + 1);
        people bits draft (i + 1))
    ;;

    let[@zero_alloc] transfer bits draft =
      draft.on_floor <- Bits.number bits draft.on_floor;
      motion bits draft;
      status bits draft;
      ground bits draft 0;
      people bits draft 0
    ;;
  end

  module Writing = Format (Bits.Writer)
  module Reading = Format (Bits.Reader)

  let places = pattern_width * pattern_depth

  type t =
    { packed : string;
      floor : int;
      motion : motion;
      status : status;
      (* Row by row, without that of the player, then everyone. *)
      tiles : (int * int * tile) list
    }

  let to_string t = t.packed
  let floor_of t = t.floor
  let motion t = t.motion
  let status t = t.status
  let iter t ~f = List.iter (fun (x, y, tile) -> f ~x ~y tile) t.tiles

  (* [None] if something in it is not valid. *)
  let of_draft draft ~packed =
    let ( let* ) = Option.bind in
    let is_cell i = if i < cells then Some () else None in
    let rec grounds i tiles =
      if i < 0
      then Some tiles
      else (
        let tile = get draft i in
        if i = middle || tile = unseen
        then grounds (i - 1) tiles
        else
          let* tile = tile_of_int tile in
          grounds (i - 1) ((x_of_cell i, y_of_cell i, tile) :: tiles))
    in
    let rec people i tiles =
      if i < 0
      then Some tiles
      else (
        let someone = Bytes.get_uint16_ne draft.people (2 * i) in
        let cell = someone / 4
        and who = someone mod 4 in
        let* () = is_cell cell in
        let tile =
          if who = human then Human else if who = zombie then Zombie else Blind_zombie
        in
        people (i - 1) ((x_of_cell cell, y_of_cell cell, tile) :: tiles))
    in
    let* people = people (draft.count - 1) [] in
    let* tiles = grounds (cells - 1) people in
    let* under = tile_of_int (get draft middle) in
    let* noise = noise_of_int draft.noise in
    let* scent = scent_of_int draft.scent in
    let* flare = flare_of_int draft.flare in
    let* task = Repair.decode_task draft.task in
    let* () = is_cell draft.stairs in
    let* () = if draft.danger <= max_danger then Some () else None in
    let* motion =
      if not draft.is_elsewhere
      then Some (Moved { dx = draft.first; dy = draft.second })
      else if draft.first < places
      then Some (Elsewhere { place = draft.first; seed = draft.second })
      else None
    in
    let status =
      { stage = (if draft.is_watching then Watching else Playing);
        needed = draft.needed;
        danger = draft.danger;
        noise;
        scent;
        stairs =
          (if draft.stairs = middle
           then None
           else Some (x_of_cell draft.stairs, y_of_cell draft.stairs));
        seconds_left = draft.seconds_left;
        under;
        catches = draft.catches;
        countdown = draft.countdown;
        flare;
        task
      }
    in
    Some { packed; floor = draft.on_floor; motion; status; tiles }
  ;;

  module Builder = struct
    type t =
      { draft : draft;
        bytes : Bytes.t;
        writer : Bits.Writer.t
      }

    let headroom = 8

    (* Enough for what is rarest in every cell, with someone on it. *)
    let max_length = 64 + (4 * cells)

    let[@zero_alloc] clear draft ~on_floor =
      draft.on_floor <- on_floor;
      draft.is_elsewhere <- true;
      draft.first <- 0;
      draft.second <- 0;
      draft.is_watching <- false;
      draft.needed <- 0;
      draft.danger <- 0;
      draft.seconds_left <- 0;
      draft.catches <- 0;
      draft.countdown <- 0;
      draft.flare <- 0;
      draft.noise <- 0;
      draft.scent <- 0;
      draft.stairs <- middle;
      draft.task <- 0;
      Bytes.fill draft.ground 0 (margin + cells) (Char.unsafe_chr unseen);
      set draft middle floor;
      draft.count <- 0
    ;;

    let create () =
      let bytes = Bytes.create (headroom + max_length) in
      let draft =
        { on_floor = 0; is_elsewhere = true; first = 0; second = 0; is_watching = false;
          needed = 0; danger = 0; seconds_left = 0; catches = 0; countdown = 0; flare = 0;
          noise = 0; scent = 0; stairs = middle; task = 0; ground = Bytes.create (margin + cells);
          people = Bytes.create (2 * cells); count = 0
        }
      in
      clear draft ~on_floor:0;
      { draft; bytes; writer = Bits.Writer.create bytes }
    ;;

    let[@zero_alloc] start t ~floor = clear t.draft ~on_floor:floor

    let[@zero_alloc] check value ~max =
      if value < 0 || value > max then invalid_arg "View.Builder"
    ;;

    let[@zero_alloc] set_status t stage ~needed ~danger ~seconds_left ~catches ~countdown =
      check needed ~max:Bits.max_number;
      check danger ~max:max_danger;
      let draft = t.draft in
      let[@inline] at_most max value = Int.max 0 (Int.min max value) in
      draft.is_watching
      <- (match stage with
          | Playing -> false
          | Watching -> true);
      draft.needed <- needed;
      draft.danger <- danger;
      draft.seconds_left <- at_most Bits.max_number seconds_left;
      draft.catches <- at_most Bits.max_number catches;
      draft.countdown <- at_most Bits.max_number countdown
    ;;

    let[@zero_alloc] set_noise t way ~dx ~dy =
      if abs dx > 1 || abs dy > 1 || (dx = 0 && dy = 0)
      then invalid_arg "View.Builder.set_noise";
      t.draft.noise <- int_of_noise way ~dx ~dy
    ;;

    let[@zero_alloc] set_scent t way ~dx ~dy =
      t.draft.scent <- int_of_scent way (arc_towards ~dx ~dy)
    ;;

    let[@zero_alloc] set_stairs t ~x ~y =
      if not (is_near ~x ~y) then invalid_arg "View.Builder.set_stairs";
      t.draft.stairs <- cell ~x ~y
    ;;

    let[@zero_alloc] set_flare t flare = t.draft.flare <- int_of_flare flare
    let[@zero_alloc] set_task t i = t.draft.task <- i

    let[@zero_alloc] set_elsewhere t ~seed ~place =
      check seed ~max:65535;
      check place ~max:(places - 1);
      t.draft.is_elsewhere <- true;
      t.draft.first <- place;
      t.draft.second <- seed
    ;;

    let[@zero_alloc] set_moved t ~dx ~dy =
      check (dx + 32768) ~max:65535;
      check (dy + 32768) ~max:65535;
      t.draft.is_elsewhere <- false;
      t.draft.first <- dx;
      t.draft.second <- dy
    ;;

    let[@zero_alloc] add_ground t ~x ~y tile =
      if not (is_near ~x ~y) then invalid_arg "View.Builder.add";
      set t.draft (cell ~x ~y) tile
    ;;

    let[@zero_alloc] add_someone t ~x ~y who =
      let draft = t.draft in
      if not (is_near ~x ~y && draft.count < cells) then invalid_arg "View.Builder.add";
      Bytes.set_uint16_ne
        draft.people
        (2 * draft.count)
        ((4 * cell ~x ~y) + who);
      draft.count <- draft.count + 1
    ;;

    let[@zero_alloc] add t ~x ~y = function
      | Human -> add_someone t ~x ~y human
      | Zombie -> add_someone t ~x ~y zombie
      | Blind_zombie -> add_someone t ~x ~y blind_zombie
      | tile -> add_ground t ~x ~y (int_of_tile tile)
    ;;

    let[@zero_alloc] add_barricade t ~x ~y ~planks:left =
      if left < 1 || left > planks then invalid_arg "View.Builder.add_barricade";
      add_ground t ~x ~y (shelf + left)
    ;;

    let[@zero_alloc] add_tracks t ~x ~y ~freshness =
      if freshness < 1 || freshness > freshest then invalid_arg "View.Builder.add_tracks";
      add_ground t ~x ~y (tracks + freshness)
    ;;

    let[@zero_alloc] add_generator t ~x ~y ~lamps =
      add_ground t ~x ~y (generator + Sides.to_int lamps)
    ;;

    let[@zero_alloc] pack t =
      Bits.Writer.start t.writer ~at:headroom;
      Writing.transfer t.writer t.draft;
      Bits.Writer.finish t.writer - headroom
    ;;

    let[@zero_alloc] bytes t = t.bytes
    let packed t = Bytes.sub_string t.bytes headroom (pack t)
    let finish t = Option.get (of_draft t.draft ~packed:(packed t))
  end

  (* Something else than what was read would come out of a number that is not valid, of bits
     that are left, and of all that could be said with less. *)
  let of_string packed =
    let builder = Builder.create () in
    match Reading.transfer (Bits.Reader.create packed) builder.draft with
    | exception (Bits.Reader.Malformed | Invalid_argument _) -> None
    | () ->
      (match String.equal (Builder.packed builder) packed with
       | true -> of_draft builder.draft ~packed
       | false | (exception Invalid_argument _) -> None)
  ;;

  let floor = floor_of
end :
sig
  type t : immutable_data

  (** The floor the player is on. *)
  val floor : t -> int

  val motion : t -> motion
  val status : t -> status

  (** Goes through the visible cells row by row, with positions relative to the player, then
      through those with someone again, for who it is. The cell of the player only comes for
      them: what is under them is in the status. *)
  val iter : t -> f:(x:int -> y:int -> tile -> unit) -> unit

  (** The bytes to send. The fewer surprises there are in a view, the fewer it takes: about 30
      for most. *)
  val to_string : t -> string

  (** [None] if this is not a view. There is a single way to write each. *)
  val of_string : string -> t option

  (** Makes views one after the other in the same buffer. *)
  module Builder : sig
    type view := t
    type t

    val create : unit -> t

    (** Unless set, the motion is [Elsewhere] with only zeros, the status is to play on the
        floor with no time left, and there is no flare, no noise, no scent, no stairs and no
        task. *)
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

    val set_flare : t -> flare -> unit [@@zero_alloc]
    val set_noise : t -> way -> dx:int -> dy:int -> unit [@@zero_alloc]

    (** From how many cells away it comes. *)
    val set_scent : t -> way -> dx:int -> dy:int -> unit [@@zero_alloc]

    (** Up to {!max_offset} cells away. There, right under the player, it is the same as
        none. *)
    val set_stairs : t -> x:int -> y:int -> unit [@@zero_alloc]

    (** The task, as encoded by {!Repair}. *)
    val set_task : t -> int -> unit [@@zero_alloc]

    (** What is on a cell, or someone. They can all come in any order, but people stay in
        theirs. The one in the middle is what is under the player. *)
    val add : t -> x:int -> y:int -> tile -> unit [@@zero_alloc]

    (** The same as adding a [Generator], without having to make one. *)
    val add_generator : t -> x:int -> y:int -> lamps:Sides.t -> unit [@@zero_alloc]

    (** The same for a [Barricade]. *)
    val add_barricade : t -> x:int -> y:int -> planks:int -> unit [@@zero_alloc]

    (** The same for [Tracks]. *)
    val add_tracks : t -> x:int -> y:int -> freshness:int -> unit [@@zero_alloc]

    val finish : t -> view

    (** To send a view without making a copy of it. It puts what {!to_string} would give in
        [bytes], from [headroom] on, and returns its length. What is before is for those who
        send it to put their headers. *)
    val pack : t -> int [@@zero_alloc]

    val bytes : t -> Bytes.t [@@zero_alloc]
    val headroom : int
  end
end)
