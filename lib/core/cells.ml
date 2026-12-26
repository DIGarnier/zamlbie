(** What there is to know about each cell around the player, looked up once for a picture
    instead of once for each pixel. *)

(** How many pixels there are in the ground of a cell. *)
let width = 2 * Decor.cell_width

let height = Decor.cell_height

include (struct
  type ('a : value mod non_float) t =
    { mutable left : int;
      mutable top : int;
      mutable columns : int;
      mutable rows : int;
      (* Row by row. It can be larger than what is in use. *)
      mutable cells : 'a array;
      outside : 'a
    }

  let create ~outside = { left = 0; top = 0; columns = 0; rows = 0; cells = [||]; outside }

  let fill t ~left ~top ~right ~bottom (f @ local) =
    t.left <- left;
    t.top <- top;
    t.columns <- Int.max 0 (right - left + 1);
    t.rows <- Int.max 0 (bottom - top + 1);
    let size = t.columns * t.rows in
    if Array.length t.cells < size then t.cells <- Array.make size t.outside;
    for row = 0 to t.rows - 1 do
      for column = 0 to t.columns - 1 do
        t.cells.((row * t.columns) + column) <- f ~x:(column + left) ~y:(row + top)
      done
    done
  ;;

  let[@inline] get t ~x ~y =
    let column = x - t.left
    and row = y - t.top in
    if column >= 0 && column < t.columns && row >= 0 && row < t.rows
    then t.cells.((row * t.columns) + column)
    else t.outside
  ;;
end :
sig
  (** Not of floats, for which reading an array would allocate. *)
  type ('a : value mod non_float) t

  (** Everything is the same out of its bounds, and there are none at first. *)
  val create : ('a : value mod non_float). outside:'a -> 'a t

  (** Starts again with other cells, for the next picture. The bounds are included. *)
  val fill
    : ('a : value mod non_float).
    'a t
    -> left:int
    -> top:int
    -> right:int
    -> bottom:int
    -> (x:int -> y:int -> 'a) @ local
    -> unit

  val get : ('a : value mod non_float). 'a t -> x:int -> y:int -> 'a [@@zero_alloc]
end)
