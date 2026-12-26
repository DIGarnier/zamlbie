(** To keep floats out of the heap when they go from one function to another. *)

external float : (float[@local_opt]) -> float# @@ portable = "%unbox_float"
external to_float : float# -> (float[@local_opt]) @@ portable = "%box_float"

open struct
  type small = float32_u

  external to_32 : (float[@local_opt]) -> (float32[@local_opt]) @@ portable
    = "%float32offloat"

  external of_32 : (float32[@local_opt]) -> (float[@local_opt]) @@ portable
    = "%floatoffloat32"

  external unboxed_32 : (float32[@local_opt]) -> small @@ portable = "%unbox_float32"
  external boxed_32 : small -> (float32[@local_opt]) @@ portable = "%box_float32"
end

(** They take half the memory of others, and keep 7 digits. *)
module Small_array : sig
  @@ portable
  type t

  (** What is in there at first is anything. *)
  val create : int -> t

  val length : t -> int [@@zero_alloc]
  val get : t -> int -> float# [@@zero_alloc]
  val set : t -> int -> float# -> unit [@@zero_alloc]
end = struct
  type t = small array

  external length : small array -> int @@ portable = "%array_length"
  external get : small array -> int -> small @@ portable = "%array_safe_get"
  external set : small array -> int -> small -> unit @@ portable = "%array_safe_set"

  external create : int -> small array @@ portable
    = "caml_make_unboxed_float32_vect_bytecode" "caml_make_unboxed_float32_vect"

  let[@inline] get t i = float (of_32 (boxed_32 (get t i)))
  let[@inline] set t i x = set t i (unboxed_32 (to_32 (to_float x)))
end
