(** Where a picture is painted. A character of the terminal shows two pixels by two, which
    are twice as high as they are wide. *)

include (struct
  type t =
    { mutable width : int;
      mutable height : int;
      (* Row by row. It can be larger than the picture. *)
      mutable pixels : Light.buffer
    }

  let create () = { width = 0; height = 0; pixels = Light.buffer 0 }

  let clear t ~columns ~height color =
    t.width <- 2 * Int.max 0 columns;
    t.height <- Int.max 0 height;
    let size = t.width * t.height in
    if Light.size t.pixels < size then t.pixels <- Light.buffer size;
    for i = 0 to size - 1 do
      Light.set t.pixels i color
    done
  ;;

  let[@inline] width t = t.width
  let[@inline] height t = t.height
  let[@inline] get t ~x ~y = Light.get t.pixels ((y * t.width) + x)

  let[@inline] paint t ~x ~y ~opacity color =
    if x >= 0 && x < t.width && y >= 0 && y < t.height
    then (
      let i = (y * t.width) + x in
      Light.set t.pixels i (Light.mix (Light.get t.pixels i) color ~amount:opacity))
  ;;

  let[@zero_alloc] show t display =
    for y = 0 to Int.min (t.height / 2) (Display.rows display) - 1 do
      for x = 0 to Int.min (t.width / 2) (Display.columns display) - 1 do
        let[@inline] quarter dx dy =
          Light.to_color (get t ~x:((2 * x) + dx) ~y:((2 * y) + dy))
        in
        Display.set
          display
          ~x
          ~y
          (Display.Character.of_quarters
             (quarter 0 0)
             (quarter 1 0)
             (quarter 0 1)
             (quarter 1 1))
      done
    done
  ;;
end :
sig
  type t

  (** Empty. It can be used for many pictures, and only grows when one is larger. *)
  val create : unit -> t

  (** Starts a picture with so many columns of characters and so many rows of pixels, all of
      a colour. *)
  val clear : t -> columns:int -> height:int -> Light.t -> unit

  (** In pixels. *)
  val width : t -> int

  val height : t -> int
  val get : t -> x:int -> y:int -> Light.t

  (** Covers a pixel, or lets it be seen through if [opacity] is not 1. Does nothing
      outside. *)
  val paint : t -> x:int -> y:int -> opacity:float @ local -> Light.t -> unit
  [@@zero_alloc]

  (** From the top left. *)
  val show : t -> Display.t -> unit
  [@@zero_alloc]
end)
