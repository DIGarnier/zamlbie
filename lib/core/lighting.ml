(** Neon tubes light the lab, and the player has a weak lamp. Generators that work and open
    exits glow. Red lights turn once the exits are open. *)

open struct
  let lamp_on () = Light.rgb 255 214 96
  let daylight () = Light.rgb 236 248 255

  (* What is seen is never darker than this. *)
  let least = 0.4

  (* A few tubes are dead from the start. The others follow one after the other as time goes
     by, and flicker before they do. More of them flicker when zombies are near. *)
  let power scene ~time ~column ~row =
    let luck = Decor.luck (Scene.decor scene) ~column ~row in
    let dead = 0.05 +. (0.6 *. Scene.time_gone scene) in
    let failing = dead +. 0.16 +. (0.12 *. float (Scene.status scene).danger) in
    if luck < dead
    then 0.
    else if luck < failing && Noise.noise (13. *. time) (100. *. luck) 0.5 < 0.45
    then 0.15
    else 1.
  ;;

  let down i size = if i >= 0 then i / size else ((i + 1) / size) - 1
end

include (struct
  (* All light changes slowly from one place to the next. It is only computed at some points,
     and is between them in between. *)
  let points = 2
  let around = Scene.reach + 2
  let side = (2 * around * points) + 1

  type t =
    { (* For each point, how bright it is, and how strong the glow is of the nearest generator
         and of the nearest exit. *)
      grid : Unboxed.Small_array.t;
      (* How red it is, for each column of points. *)
      alarm : Unboxed.Small_array.t
    }

  let channels = 3

  let create () =
    { grid = Unboxed.Small_array.create (channels * side * side);
      alarm = Unboxed.Small_array.create side
    }
  ;;

  let brightest = 1.25

  (* In cells, from the middle of the one where the player is. *)
  let[@inline] place point = (float point /. float points) -. float around

  (* Lets a source light the points it can reach. Only the strongest light counts: together
     they would hide everything. *)
  let spread t ~channel ~x ~y ~reach (light @ local) =
    let first at = Int.max 0 (Float.to_int ((at -. reach +. float around) *. float points))
    and last at =
      Int.min (side - 1) (Float.to_int ((at +. reach +. float around) *. float points) + 1)
    in
    for row = first y to last y do
      for column = first x to last x do
        let i = (channels * ((row * side) + column)) + channel in
        let light =
          light
            ~dx:(Unboxed.float (place column -. x))
            ~dy:(Unboxed.float (place row -. y))
        in
        let before = Unboxed.Small_array.get t.grid i in
        if Unboxed.to_float light > Unboxed.to_float before
        then Unboxed.Small_array.set t.grid i light
      done
    done
  ;;

  let start t ~player:#(player_x, player_y) =
    for row = 0 to side - 1 do
      for column = 0 to side - 1 do
        let far = Float.hypot (place column -. player_x) (place row -. player_y) /. 3.2 in
        let i = channels * ((row * side) + column) in
        let lamp = Unboxed.float (Float.max least (0.8 /. (1. +. (far *. far)))) in
        Unboxed.Small_array.set t.grid i lamp;
        Unboxed.Small_array.set t.grid (i + 1) #0.;
        Unboxed.Small_array.set t.grid (i + 2) #0.
      done
    done
  ;;

  (* They hang from the ceiling, one for each [Decor.tube_width] by [Decor.tube_depth] cells,
     and are two cells long. *)
  let add_tubes t scene ~time =
    let width = Decor.tube_width
    and depth = Decor.tube_depth in
    let #(at_x, at_y) = Scene.place scene ~x:0 ~y:0 in
    let reach = around + 3 in
    for row = down (at_y - reach) depth to down (at_y + reach) depth do
      for column = down (at_x - reach) width to down (at_x + reach) width do
        let power = power scene ~time ~column ~row in
        if power > 0.
        then
          spread
            t
            ~channel:0
            ~x:(float ((column * width) - at_x) +. (float (width - 1) /. 2.))
            ~y:(float ((row * depth) - at_y) +. (float (depth - 1) /. 2.))
            ~reach:3.7
            (fun ~dx ~dy ->
              let dx = Float.max 0. (Float.abs (Unboxed.to_float dx) -. 1.)
              and dy = Unboxed.to_float dy in
              let far = ((dx *. dx) +. (dy *. dy)) /. 5. in
              Unboxed.float (1.1 *. power /. (1. +. (far *. far))))
      done
    done
  ;;

  (* Whether a flare shines in sight. *)
  let add_glows t scene ~time =
    let mutable has_flare = false in
    let glow ~fades ~channel ~strength ~x ~y =
      spread t ~channel ~x:(float x) ~y:(float y) ~reach:(strength /. fades) (fun ~dx ~dy ->
        let far = Float.hypot (Unboxed.to_float dx) (Unboxed.to_float dy) in
        Unboxed.float (strength -. (fades *. far)))
    in
    for y = -Scene.reach to Scene.reach do
      for x = -Scene.reach to Scene.reach do
        match Scene.ground scene ~x ~y with
        | Some (Generator { lamps }) when Sides.works lamps ->
          glow ~fades:0.09 ~channel:1 ~strength:0.3 ~x ~y
        | Some Exit_open -> glow ~fades:0.09 ~channel:2 ~strength:0.15 ~x ~y
        | Some Fuse_light ->
          glow ~fades:0.2 ~channel:1 ~strength:(0.1 +. (0.25 *. Glow.blink ~time)) ~x ~y
        | Some Flare_light ->
          has_flare <- true;
          let flicker = Glow.flicker ~time in
          glow ~fades:0.3 ~channel:0 ~strength:(1.1 +. (0.3 *. flicker)) ~x ~y;
          glow ~fades:0.2 ~channel:2 ~strength:(0.3 +. (0.15 *. flicker)) ~x ~y
        | Some _ | None -> ()
      done
    done;
    has_flare
  ;;

  (* It hardly shows in the light of a flare, and gives way when the edges of the screen are red
     too: those tell how near zombies are. *)
  let turn_alarm t scene ~time ~has_flare =
    let calm = 1. -. (0.2 *. float (Scene.status scene).danger) in
    let strength = if has_flare then 0.25 else calm in
    let #(at_x, _) = Scene.place scene ~x:0 ~y:0 in
    for i = 0 to side - 1 do
      Unboxed.Small_array.set
        t.alarm
        i
        (if Scene.is_alarm_on scene
         then (
           let along = (place i +. float at_x) /. float View.pattern_width in
           let turn = Float.cos (2. *. Float.pi *. ((time /. 1.7) -. along)) in
           Unboxed.float (strength *. (0.3 +. (0.35 *. Float.max 0. turn))))
         else #0.)
    done
  ;;

  let update t scene ~time ~player =
    start t ~player;
    add_tubes t scene ~time;
    let has_flare = add_glows t scene ~time in
    turn_alarm t scene ~time ~has_flare
  ;;


  (* The point before a pixel, and how far it is from there to the next one. Points are in
     the middle of cells, and between them. *)
  let[@inline] position pixel ~size =
    let step = size / points in
    let last = (step * (side - 1)) - 1 in
    let pixel = pixel + (size * around) - (size / 2) in
    let pixel = Int.max 0 (Int.min last pixel) in
    #(pixel / step, Unboxed.float ((float (pixel mod step) +. 0.5) /. float step))
  ;;

  let[@inline] between a b ~k =
    let a = Unboxed.to_float a
    and b = Unboxed.to_float b in
    Unboxed.float (a +. ((b -. a) *. Unboxed.to_float k))
  ;;

  let[@inline] channel t c ~column ~row ~kx ~ky =
    let[@inline] at ~column ~row =
      Unboxed.Small_array.get t.grid ((channels * ((row * side) + column)) + c)
    in
    let[@inline] along row = between (at ~column ~row) (at ~column:(column + 1) ~row) ~k:kx in
    between (along row) (along (row + 1)) ~k:ky
  ;;

  let brightness t ~x ~y =
    let #(column, kx) = position x ~size:Cells.width
    and #(row, ky) = position y ~size:Cells.height in
    channel t 0 ~column ~row ~kx ~ky
  ;;

  let[@zero_alloc] shine t ~x ~y color =
    let #(column, kx) = position x ~size:Cells.width
    and #(row, ky) = position y ~size:Cells.height in
    let[@inline] alarm column = Unboxed.Small_array.get t.alarm column in
    let bright = Unboxed.to_float (channel t 0 ~column ~row ~kx ~ky)
    and generator = channel t 1 ~column ~row ~kx ~ky
    and exit = channel t 2 ~column ~row ~kx ~ky
    and alarm = Unboxed.to_float (between (alarm column) (alarm (column + 1)) ~k:kx) in
    let lit =
      Light.tint ~r:(bright *. (0.95 +. (0.5 *. alarm))) ~gb:(bright *. (1. -. alarm)) color
    in
    (* What is dark by itself stays darker. *)
    let[@inline] glow source ~amount =
      Light.mix
        lit
        (Light.scale (0.3 +. (0.7 *. bright)) source)
        ~amount:(Unboxed.to_float amount) [@nontail]
    in
    if Unboxed.to_float generator > Unboxed.to_float exit
    then glow (lamp_on ()) ~amount:generator
    else if Unboxed.to_float exit > 0.
    then glow (daylight ()) ~amount:exit
    else lit
  ;;

  let to_byte light ~brightest =
    Int.max 0 (Int.min 255 (Float.to_int ((Unboxed.to_float light *. 255. /. brightest) +. 0.5)))
  ;;

  let write t (bytes : (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t) =
    for i = 0 to (side * side) - 1 do
      let get channel = Unboxed.Small_array.get t.grid ((channels * i) + channel) in
      bytes.{4 * i} <- to_byte (get 0) ~brightest;
      bytes.{(4 * i) + 1} <- to_byte (get 1) ~brightest:1.;
      bytes.{(4 * i) + 2} <- to_byte (get 2) ~brightest:1.;
      bytes.{(4 * i) + 3}
      <- to_byte (Unboxed.Small_array.get t.alarm (i mod side)) ~brightest:1.
    done
  ;;
end :
sig
  (** The light at a moment, around the player. *)
  type t

  (** In the dark. It can be used for many pictures. *)
  val create : unit -> t

  (** [time] is in seconds, from anywhere. [player] is where the player is on the way from
      one cell to the other, in cells. *)
  val update : t -> Scene.t -> time:float -> player:#(float * float) -> unit

  (** Given a pixel, from the corner of the cell the player is on. It is at least 0.4:
      nothing that is seen is lost in the dark. *)
  val brightness : t -> x:int -> y:int -> float# [@@zero_alloc]

  (** What something of this colour looks like there. *)
  val shine : t -> x:int -> y:int -> Light.t -> Light.t
  [@@zero_alloc]

  (** Light is computed at some points, and is between them in between. There are [points]
      of them in a cell along each axis, and [side] in all, from the middle of the cell that is
      [around] cells away from the player. *)
  val points : int

  val around : int
  val side : int

  (** For what lights the picture instead of {!shine}: four bytes for each point. They are the
      brightness, where 255 is {!brightest}, how much light there is from generators, from
      exits, and from the alarm. *)
  val write
    :  t
    -> (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
    -> unit

  val brightest : float
end)
