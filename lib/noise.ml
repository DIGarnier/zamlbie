(** Numbers that look random, but are always the same for the same place. *)

let smooth k = k *. k *. (3. -. (2. *. k))

(* From 0 to 1, as [k] goes from [low] to [high]. *)
let rise k ~low ~high = smooth (Float.max 0. (Float.min 1. ((k -. low) /. (high -. low))))

(* A number from 0 to 1, always the same for a place. *)
let[@inline] chance x y z =
  let h = (x * 374_761_393) + (y * 668_265_263) + (z * 1_440_662_683) in
  let h = (h lxor ((h land 0xffff_ffff) lsr 13)) * 1_274_126_177 in
  float ((h lxor (h lsr 16)) land 0xffff) /. 65_535.
;;

let[@inline] wrap i size = ((i mod size) + size) mod size

(* The same, but it changes little by little around it. It repeats after so many [columns]
   and [rows]. *)
let repeated_noise ~columns ~rows x y z =
  let x0 = Float.floor x
  and y0 = Float.floor y
  and z0 = Float.floor z in
  let kx = smooth (x -. x0)
  and ky = smooth (y -. y0)
  and kz = smooth (z -. z0) in
  let left = wrap (Float.to_int x0) columns
  and top = wrap (Float.to_int y0) rows
  and z = Float.to_int z0 in
  let right = if left + 1 = columns then 0 else left + 1
  and bottom = if top + 1 = rows then 0 else top + 1 in
  let[@inline] between a b k = a +. ((b -. a) *. k) in
  let[@inline] along y z = between (chance left y z) (chance right y z) kx in
  let[@inline] across z = between (along top z) (along bottom z) ky in
  if kz = 0. then across z else between (across z) (across (z + 1)) kz
;;

let noise = repeated_noise ~columns:(1 lsl 40) ~rows:(1 lsl 40)

(* The same with some smaller details. *)
let cloud x y z =
  (0.75 *. noise x y z) +. (0.25 *. noise (2.1 *. x) (2.1 *. y) (1.7 *. z))
;;
