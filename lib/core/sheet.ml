(** The cells of the lab, each painted once and kept until it has to change. What draws them
    on the screen, such as a graphics card, lights them and moves them as often as it wants
    without asking for more.

    A sheet has slots for cells, by row and column. The slot of a cell only depends on its
    place, so that it stays while the player moves. A slot has two parts, one under the
    other: the ground, then what stands on it, which is higher than the cell. *)

(** Bytes that JavaScript can share. *)
type bytes = (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

(** What can be seen at once must not be larger. *)
let columns = 48

let rows = 48

(** In pixels. *)
let slot_width = Cells.width

let ground_height = Cells.height

(** Things start that many pixels behind their cell. *)
let behind = 8

let things_height = behind + Cells.height + 4
let slot_height = ground_height + things_height
let width = columns * slot_width

(** The last row is for people, tracks and the light of flares, see {!person}. *)
let height = (rows + 1) * slot_height

let bytes_of_color = 4
let bytes_of_finish = 2

(** The second byte of a finish for what is seen or not, but never in part. *)
let whole = 255

open struct
  (* All that the shape of a cell can depend on in its neighbours, in 3 bits. *)
  let kind : Scene.ground option -> int = function
    | None -> 0
    | Some (Floor | Tracks _ | Fuse_light | Flare_light) -> 1
    | Some Wall -> 2
    | Some Glass -> 3
    | Some (Exit_closed | Exit_open) -> 4
    | Some Shelf -> 5
    | Some (Stairs_up | Stairs_down | Generator _ | Daylight | Barricade _) -> 6
  ;;

  (* And in itself, in 7 bits: it all fits in the 31 of a browser. Tracks and the light of
     flares are drawn apart. *)
  let details : Scene.ground -> int = function
    | Floor | Tracks _ | Fuse_light | Flare_light -> 0
    | Wall -> 1
    | Glass -> 2
    | Stairs_up -> 3
    | Stairs_down -> 4
    | Exit_closed -> 5
    | Exit_open -> 6
    | Daylight -> 7
    | Shelf -> 8
    | Barricade { planks } -> 9 + planks
    | Generator { lamps } -> 13 + Sides.to_int lamps
  ;;

  (* Stains spread step by step. *)
  let ages = 24
end

include (struct
  type t =
    { colors : bytes;
      finishes : bytes;
      (* For each slot, what it was painted from. *)
      looks : int array;
      places : int array;
      painted_ages : int array;
      mutable decor : Decor.t option
    }

  let nothing = -1

  let colors t = t.colors
  let finishes t = t.finishes

  let clear t ~column ~row =
    t.looks.((row * columns) + column) <- nothing;
    for y = row * slot_height to ((row + 1) * slot_height) - 1 do
      let start = (y * width) + (column * slot_width) in
      let clear bytes size =
        Bigarray.Array1.(fill (sub bytes (size * start) (size * slot_width)) 0)
      in
      clear t.colors bytes_of_color;
      clear t.finishes bytes_of_finish
    done
  ;;

  (* Over what is already there, which can be seen through. *)
  let paint t ~column ~row ~first #{ Tile.dx; dy; plan; least; opacity; color } =
    let x = (column * slot_width) + dx
    and y = (row * slot_height) + first + dy in
    let i = (y * width) + x in
    let at channel = (bytes_of_color * i) + channel in
    let under = float t.colors.{at 3} /. 255.
    and opacity = Unboxed.to_float opacity in
    let total = opacity +. (under *. (1. -. opacity)) in
    let put channel value =
      let before = float t.colors.{at channel} in
      let mixed = ((value *. opacity) +. (before *. under *. (1. -. opacity))) /. total in
      t.colors.{at channel} <- Int.max 0 (Int.min 255 (Float.to_int (mixed +. 0.5)))
    in
    if opacity >= 0.5 || under = 0.
    then (
      t.finishes.{bytes_of_finish * i} <- least * 255 / 100;
      t.finishes.{(bytes_of_finish * i) + 1} <- (if plan = Tile.whole then whole else plan));
    let #(r, g, b) = Light.channels color in
    put 0 r;
    put 1 g;
    put 2 b;
    t.colors.{at 3} <- Float.to_int ((total *. 255.) +. 0.5)
  ;;

  let paint_ground t ~column ~row pixel = paint t ~column ~row ~first:0 pixel
  let paint_things t ~column ~row pixel = paint t ~column ~row ~first:(ground_height + behind) pixel

  let person (role : Game.role) ~is_blind ~is_player =
    let who =
      match role with
      | Human -> 0
      | Zombie -> if is_blind then 2 else 1
    in
    (2 * who) + Bool.to_int is_player
  ;;

  let people = 6
  let tracks ~freshness = people - 1 + freshness
  let fuse_light = people + View.freshest
  let flare_light = fuse_light + 1

  let create () =
    let bytes size = Bigarray.(Array1.create int8_unsigned c_layout (size * width * height)) in
    let numbers () = Array.make (columns * (rows + 1)) nothing in
    let t =
      { colors = bytes bytes_of_color;
        finishes = bytes bytes_of_finish;
        looks = numbers ();
        places = numbers ();
        painted_ages = numbers ();
        decor = None
      }
    in
    Bigarray.Array1.fill t.colors 0;
    Bigarray.Array1.fill t.finishes 0;
    let row = rows in
    List.iter
      (fun (role, is_blind) ->
        List.iter
          (fun is_player ->
            let column = person role ~is_blind ~is_player in
            Person.draw_marker ~is_player (paint_ground t ~column ~row);
            Person.draw role ~is_blind ~is_player (paint_things t ~column ~row))
          [ false; true ])
      [ (Game.Human, false); (Zombie, false); (Zombie, true) ];
    Tile.draw_fuse_light (paint_ground t ~column:fuse_light ~row);
    Tile.draw_flare_light (paint_ground t ~column:flare_light ~row);
    for freshness = 1 to View.freshest do
      Tile.draw_tracks (paint_ground t ~column:(tracks ~freshness) ~row) ~freshness
    done;
    t
  ;;

  let column_of_place x = Noise.wrap x columns
  let row_of_place y = Noise.wrap y rows

  let update t scene known ~left ~top ~right ~bottom ~patience ~f:(changed @ local) =
    let decor = Scene.decor scene in
    (match t.decor with
     | Some before when before == decor -> ()
     | Some _ | None ->
       Array.fill t.looks 0 (Array.length t.looks) nothing;
       t.decor <- Some decor);
    let age = Float.to_int (float ages *. Scene.time_gone scene) in
    let lab = Tile.lab scene known ~time_gone:(float age /. float ages) in
    let patience = ref patience
    and is_done = ref true in
    for y = Int.max top (bottom - rows + 1) to bottom do
      for x = Int.max left (right - columns + 1) to right do
        match Cells.get known ~x ~y with
        | None -> ()
        | Some ground ->
          let #(at_x, at_y) = Scene.place scene ~x ~y in
          let column = column_of_place at_x
          and row = row_of_place at_y in
          let slot = (row * columns) + column in
          let look =
            let kind dx dy = kind (Cells.get known ~x:(x + dx) ~y:(y + dy)) in
            let[@inline] add look dx dy = (look lsl 3) lor kind dx dy in
            let look = add (add (add (details ground) (-1) (-1)) 0 (-1)) 1 (-1) in
            add (add (add (add (add look (-1) 0) 1 0) (-1) 1) 0 1) 1 1
          and place = (at_y * 65_536) + at_x in
          let is_right = t.looks.(slot) = look && t.places.(slot) = place in
          let is_wanted =
            (not is_right)
            || (t.painted_ages.(slot) <> age
                &&
                if !patience > 0
                then (
                  decr patience;
                  true)
                else (
                  is_done := false;
                  false))
          in
          if is_wanted
          then (
            clear t ~column ~row;
            Tile.draw_low lab ground ~x ~y (paint_ground t ~column ~row);
            Tile.draw_high lab ground ~x ~y (paint_things t ~column ~row);
            t.looks.(slot) <- look;
            t.places.(slot) <- place;
            t.painted_ages.(slot) <- age;
            changed ~column ~row)
      done
    done;
    !is_done
  ;;
end :
sig
  type t

  val create : unit -> t

  (** Red, green, blue and opacity. *)
  val colors : t -> bytes

  (** How well lit it must be at least, 255 being full light, or 0 for what is lit as it
      should. Then the row of the cell it stands on, or {!whole}. See {!Tile.pixel}. *)
  val finishes : t -> bytes

  (** Paints the cells that changed among those between the bounds, which are included, and
      calls [f] with the slot of each. As time goes by all of them get dirtier, but no more
      than [patience] are painted for this only. Returns whether there is nothing left. *)
  val update
    :  t
    -> Scene.t
    -> Scene.ground option Cells.t
    -> left:int
    -> top:int
    -> right:int
    -> bottom:int
    -> patience:int
    -> f:(column:int -> row:int -> unit) @ local
    -> bool

  (** The slot of a place, as [Scene.place] gives it. *)
  val column_of_place : int -> int

  val row_of_place : int -> int

  (** The columns in the last row. The marker of a person is their ground. *)
  val person : Game.role -> is_blind:bool -> is_player:bool -> int

  val tracks : freshness:int -> int
  val fuse_light : int
  val flare_light : int
end)
