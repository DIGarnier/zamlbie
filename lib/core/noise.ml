(** Numbers that look random, but are always the same for the same place. *)

include (struct
  let[@inline] smooth (k @ local) = Unboxed.float (k *. k *. (3. -. (2. *. k)))

  let[@inline] rise (k @ local) ~(low @ local) ~(high @ local) =
    let k = (k -. low) /. (high -. low) in
    if k <= 0. then #0. else if k >= 1. then #1. else smooth k [@nontail]
  ;;

  let[@inline] bits x y z =
    let h = (x * 374_761_393) + (y * 668_265_263) + (z * 1_440_662_683) in
    let h = (h lxor ((h land 0xffff_ffff) lsr 13)) * 1_274_126_177 in
    (h lxor (h lsr 16)) land 0xffff
  ;;

  let[@inline] chance x y z = Unboxed.float (float (bits x y z) /. 65_535.)
  let[@inline] wrap i size = ((i mod size) + size) mod size

  let[@zero_alloc] repeated_noise ~columns ~rows x y z =
    let x0 = Float.to_int (Float.floor x)
    and y0 = Float.to_int (Float.floor y)
    and z0 = Float.to_int (Float.floor z) in
    let kx = smooth (x -. float x0)
    and ky = smooth (y -. float y0)
    and kz = smooth (z -. float z0) in
    let left = wrap x0 columns
    and top = wrap y0 rows in
    let right = if left + 1 = columns then 0 else left + 1
    and bottom = if top + 1 = rows then 0 else top + 1 in
    let[@inline] between a b k =
      let a = Unboxed.to_float a in
      Unboxed.float (a +. ((Unboxed.to_float b -. a) *. Unboxed.to_float k))
    in
    let[@inline] along y z = between (chance left y z) (chance right y z) kx in
    let[@inline] across z = between (along top z) (along bottom z) ky in
    if Unboxed.to_float kz = 0.
    then across z0
    else between (across z0) (across (z0 + 1)) kz
  ;;

  let[@inline] noise x y z =
    Unboxed.to_float (repeated_noise ~columns:(1 lsl 29) ~rows:(1 lsl 29) x y z)
  ;;

  let cloud x y z =
    (0.75 *. noise x y z) +. (0.25 *. noise (2.1 *. x) (2.1 *. y) (1.7 *. z))
  ;;
end :
sig
  @@ portable

  (** From 0 to 1, smoothly, as it goes from [low] to [high]. *)
  val rise : float @ local -> low:float @ local -> high:float @ local -> float#
  [@@zero_alloc]

  (** From 0 to 1. *)
  val chance : int -> int -> int -> float#
  [@@zero_alloc]

  (** Modulo, never negative. *)
  val wrap : int -> int -> int
  [@@zero_alloc]

  (** From 0 to 1 as well, but it changes little by little around it. It repeats after so many
      [columns] and [rows]. *)
  val repeated_noise : columns:int -> rows:int -> float -> float -> float -> float#
  [@@zero_alloc]

  (** The same without repeating. *)
  val noise : float -> float -> float -> float

  (** The same with some smaller details. *)
  val cloud : float -> float -> float -> float
end)
