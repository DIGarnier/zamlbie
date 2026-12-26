(** A colour of the screen. Nobody needs to know that it is a whole number, only that it
    is never on the heap. *)

include (struct
  type t = int

  let[@inline] byte n = Int.max 0 (Int.min 255 n)
  let[@inline] rgb ~r ~g ~b = (byte r lsl 16) lor (byte g lsl 8) lor byte b
  let black = 0
  let[@inline] red t = t lsr 16
  let[@inline] green t = (t lsr 8) land 0xff
  let[@inline] blue t = t land 0xff
  let[@inline] equal (a : t) b = a = b

  let[@inline] distance a b =
    let r = red a - red b
    and g = green a - green b
    and b = blue a - blue b in
    (r * r) + (g * g) + (b * b)
  ;;

  let[@inline] to_bits t = t
  let[@inline] of_bits bits = bits land 0xff_ffff
end :
sig
  @@ portable
  type t : immediate

  (** What is not from 0 to 255 is brought back there. *)
  val rgb : r:int -> g:int -> b:int -> t
  [@@zero_alloc]

  val black : t
  val red : t -> int [@@zero_alloc]
  val green : t -> int [@@zero_alloc]
  val blue : t -> int [@@zero_alloc]
  val equal : t -> t -> bool [@@zero_alloc]

  (** How different they are: the square of a distance. *)
  val distance : t -> t -> int
  [@@zero_alloc]

  (** As 24 bits, for a colour to fit in something else. *)
  val to_bits : t -> int
  [@@zero_alloc]

  (** Only looks at the 24 lowest bits. *)
  val of_bits : int -> t
  [@@zero_alloc]
end)
