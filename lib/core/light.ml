(** Light of any colour, before it is shown: unlike a {!Color}, it can be brighter than what
    the screen can do. It is made of three floats that are never on the heap, so that a
    picture can be computed without allocating. *)

include (struct
  type t =
    #{ r : float#;
       g : float#;
       b : float#
     }

  let[@inline] of_floats ~r ~g ~b =
    #{ r = Unboxed.float r; g = Unboxed.float g; b = Unboxed.float b }
  ;;

  let[@inline] rgb r g b = of_floats ~r:(float r) ~g:(float g) ~b:(float b)

  let[@inline] tint ~r ~gb t =
    #{ r = Unboxed.float (Unboxed.to_float t.#r *. r);
       g = Unboxed.float (Unboxed.to_float t.#g *. gb);
       b = Unboxed.float (Unboxed.to_float t.#b *. gb)
     }
  ;;

  let[@inline] scale k t = tint ~r:k ~gb:k t

  let[@inline] mix a b ~amount =
    let[@inline] channel a b =
      let a = Unboxed.to_float a in
      Unboxed.float (a +. ((Unboxed.to_float b -. a) *. amount))
    in
    #{ r = channel a.#r b.#r; g = channel a.#g b.#g; b = channel a.#b b.#b }
  ;;

  let[@inline] grey t =
    let[@inline] part share channel = share *. Unboxed.to_float channel in
    let grey = Unboxed.float (part 0.3 t.#r +. part 0.5 t.#g +. part 0.2 t.#b) in
    #{ r = grey; g = grey; b = grey }
  ;;

  let[@inline] to_color t =
    (* In steps, so that neighbours are often the same and take less to send. *)
    let[@inline] channel c = 4 * Float.to_int ((Unboxed.to_float c /. 4.) +. 0.5) in
    Color.rgb ~r:(channel t.#r) ~g:(channel t.#g) ~b:(channel t.#b)
  ;;

  let channels t = #(Unboxed.to_float t.#r, Unboxed.to_float t.#g, Unboxed.to_float t.#b)

  module Array = Unboxed.Small_array

  type buffer = Array.t

  let buffer size = Array.create (3 * size)
  let size buffer = Array.length buffer / 3

  let[@inline] get buffer i =
    let[@inline] channel j = Array.get buffer ((3 * i) + j) in
    #{ r = channel 0; g = channel 1; b = channel 2 }
  ;;

  let[@inline] set buffer i t =
    let[@inline] channel j c = Array.set buffer ((3 * i) + j) c in
    channel 0 t.#r;
    channel 1 t.#g;
    channel 2 t.#b
  ;;
end :
sig
  @@ portable
  type t : float64 & float64 & float64

  (** Each from 0 to 255 when the screen can show it. *)
  val rgb : int -> int -> int -> t
  [@@zero_alloc]

  val scale : float @ local -> t -> t [@@zero_alloc]

  (** Changes the red, and the two others together. *)
  val tint : r:float @ local -> gb:float @ local -> t -> t
  [@@zero_alloc]

  (** From the first, for 0, to the second, for 1. *)
  val mix : t -> t -> amount:float @ local -> t
  [@@zero_alloc]

  (** As bright, without colour. *)
  val grey : t -> t
  [@@zero_alloc]

  (** The closest the screen can do. *)
  val to_color : t -> Color.t
  [@@zero_alloc]

  (** Red, green and blue. *)
  val channels : t -> #(float * float * float)

  (** Room for so many of them, side by side. What is in there at first is anything. *)
  type buffer

  val buffer : int -> buffer
  val size : buffer -> int [@@zero_alloc]
  val get : buffer -> int -> t [@@zero_alloc]
  val set : buffer -> int -> t -> unit [@@zero_alloc]
end)
