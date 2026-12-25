(** What a player sees at one moment, packed the way it is sent to them. *)

type tile =
  | Floor
  | Wall
  | Glass
  | Stairs_up
  | Stairs_down
  | Human
  | Zombie

(** The furthest a cell can be from the player, along each axis. It is what the client
    can show: sending more would only help those who cheat. *)
let max_offset = 10

include (struct
  (* The floor, then 3 bytes per visible cell: its position relative to the player,
     as two signed bytes, and its tile. *)
  type t = string

  let header = 1
  let cell_size = 3

  let[@zero_alloc] int_of_tile = function
    | Floor -> 0
    | Wall -> 1
    | Glass -> 2
    | Stairs_up -> 3
    | Stairs_down -> 4
    | Human -> 5
    | Zombie -> 6
  ;;

  let tile_of_int = function
    | 0 -> Some Floor
    | 1 -> Some Wall
    | 2 -> Some Glass
    | 3 -> Some Stairs_up
    | 4 -> Some Stairs_down
    | 5 -> Some Human
    | 6 -> Some Zombie
    | _ -> None
  ;;

  let to_string t = t

  let of_string s =
    let cells = (String.length s - header) / cell_size in
    let is_valid i = Option.is_some (tile_of_int (Char.code s.[header + (i * cell_size) + 2])) in
    if String.length s = header + (cells * cell_size) && Seq.for_all is_valid (Seq.init cells Fun.id)
    then Some s
    else None
  ;;

  let floor t = Char.code t.[0]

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
      t.at <- headroom + header
    ;;

    let[@zero_alloc] add t ~x ~y tile =
      if x < -max_offset || x > max_offset || y < -max_offset || y > max_offset
      then invalid_arg "View.Builder.add";
      let at = t.at in
      Bytes.set t.bytes at (Char.unsafe_chr (x land 255));
      Bytes.set t.bytes (at + 1) (Char.unsafe_chr (y land 255));
      Bytes.set t.bytes (at + 2) (Char.unsafe_chr (int_of_tile tile));
      t.at <- at + cell_size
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

  (** Goes through the visible cells, with positions relative to the player. *)
  val iter : t -> f:(x:int -> y:int -> tile -> unit) -> unit

  val to_string : t -> string

  (** [None] if this is not a view. *)
  val of_string : string -> t option

  (** Makes views one after the other in the same buffer. *)
  module Builder : sig
    type view := t
    type t

    val create : max_cells:int -> t
    val start : t -> floor:int -> unit [@@zero_alloc]
    val add : t -> x:int -> y:int -> tile -> unit [@@zero_alloc]
    val finish : t -> view

    (** To send a view without making a copy of it: it is in [bytes], from [headroom] on.
        What is before is for those who send it to put their headers. *)
    val bytes : t -> Bytes.t [@@zero_alloc]

    val headroom : int
    val length : t -> int [@@zero_alloc]
  end
end)
