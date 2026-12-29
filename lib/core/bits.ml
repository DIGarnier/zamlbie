(** Numbers of any size, one after the other in bytes.

    The writer and the reader have the same signature: both take a number and give one back.
    The writer gives the one it has written, and the reader ignores it for the one it has
    read. What goes through all the fields of something, and puts back what it is given, can
    then do both: a format is only described once. *)
module type S = sig
  type t

  (** Whether the numbers given matter, which may take time to find. *)
  val is_writing : bool

  (** A number of [count] bits, 33 at most. *)
  val bits : t -> count:int -> int -> int [@@zero_alloc]

  (** Any number up to {!max_number}. The smaller it is, the fewer bits it takes: 1 for 0, 3
      up to 2, 5 up to 6, and so on. *)
  val number : t -> int -> int [@@zero_alloc]

  val bool : t -> bool -> bool [@@zero_alloc]
end

let max_number = 65_535

module Writer : sig
  include S

  (** In these bytes, which are never made larger. *)
  val create : Bytes.t -> t

  (** From this byte on. *)
  val start : t -> at:int -> unit [@@zero_alloc]

  (** Fills the last byte with zeros. Returns where the next one would be. *)
  val finish : t -> int [@@zero_alloc]
end = struct
  type t =
    { bytes : Bytes.t;
      mutable at : int;
      (* The bits that don't make a byte yet, less than 8, and how many they are. *)
      mutable rest : int;
      mutable count : int
    }

  let is_writing = true
  let create bytes = { bytes; at = 0; rest = 0; count = 0 }

  let[@zero_alloc] start t ~at =
    t.at <- at;
    t.rest <- 0;
    t.count <- 0
  ;;

  let[@zero_alloc] bits t ~count value =
    if value < 0 || value lsr count <> 0 then invalid_arg "Bits.Writer.bits";
    let all = (t.rest lsl count) lor value in
    let left = ref (t.count + count) in
    while !left >= 8 do
      left := !left - 8;
      Bytes.set t.bytes t.at (Char.unsafe_chr ((all lsr !left) land 255));
      t.at <- t.at + 1
    done;
    t.rest <- all land ((1 lsl !left) - 1);
    t.count <- !left;
    value
  ;;

  (* As many zeros as there are bits after the first one, which is always 1. *)
  let[@zero_alloc] number t value =
    if value < 0 || value > max_number then invalid_arg "Bits.Writer.number";
    let after = ref 0 in
    while (value + 1) lsr (!after + 1) > 0 do
      incr after
    done;
    bits t ~count:((2 * !after) + 1) (value + 1) - 1
  ;;

  let[@zero_alloc] bool t value = bits t ~count:1 (Bool.to_int value) = 1

  let[@zero_alloc] finish t =
    if t.count > 0
    then (
      let _ : int = bits t ~count:(8 - t.count) 0 in
      ());
    t.at
  ;;
end

module Reader : sig
  include S

  (** There is nothing left, or no such number. *)
  exception Malformed

  val create : string -> t
end = struct
  type t =
    { bytes : string;
      (* In bits. *)
      mutable at : int
    }

  exception Malformed

  let is_writing = false
  let create bytes = { bytes; at = 0 }

  let[@zero_alloc] next t =
    if t.at >= 8 * String.length t.bytes then raise Malformed;
    let byte = Char.code t.bytes.[t.at / 8] in
    let bit = (byte lsr (7 - (t.at mod 8))) land 1 in
    t.at <- t.at + 1;
    bit
  ;;

  let[@zero_alloc] bits t ~count _ =
    let value = ref 0 in
    for _ = 1 to count do
      value := (!value lsl 1) lor next t
    done;
    !value
  ;;

  let[@zero_alloc] number t _ =
    let after = ref 0 in
    while next t = 0 do
      incr after;
      if !after > 16 then raise Malformed
    done;
    let value = (1 lsl !after) lor bits t ~count:!after 0 in
    if value > max_number + 1 then raise Malformed;
    value - 1
  ;;

  let[@zero_alloc] bool t _ = next t = 1
end
