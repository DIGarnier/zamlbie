(** What makes the lab look used: which lights fail, and where blood and dirt spread. Clients
    make it all from the seed of the game, once for each floor, so that everyone sees the
    same. It repeats as [View.pattern_width] and [View.pattern_depth] tell. *)

(** The ground of a cell, in pixels. *)
let cell_width = 6

let cell_height = 4

(** Neon tubes hang from the ceiling, one for each [tube_width] by [tube_depth] cells. *)
let tube_width = 4

let tube_depth = 5

include (struct
  (* For each pixel of the pattern, row by row, and for each tube. There is another row of
     cells at the top, as walls are drawn over the cell behind them. *)
  type t =
    { blood : Unboxed.Small_array.t;
      dirt : Unboxed.Small_array.t;
      luck : float iarray
    }

  let width = View.pattern_width * cell_width
  let height = View.pattern_depth * cell_height
  let tube_columns = View.pattern_width / tube_width
  let tube_rows = View.pattern_depth / tube_depth

  let make ~seed ~floor =
    let level = 4 * ((256 * seed) + floor) in
    let every_pixel f =
      let size = width * (cell_height + height) in
      let pixels = Unboxed.Small_array.create size in
      for i = 0 to size - 1 do
        let row = Noise.wrap ((i / width) - cell_height) height in
        let value = f (float (i mod width) /. float width) (float row /. float height) in
        Unboxed.Small_array.set pixels i (Unboxed.float value)
      done;
      pixels
    in
    (* With so many details in the pattern. *)
    let noise ~columns ~rows x y layer =
      Unboxed.to_float
        (Noise.repeated_noise
           ~columns
           ~rows
           (x *. float columns)
           (y *. float rows)
           (float (level + layer)))
    in
    { blood =
        every_pixel (fun x y ->
          (0.75 *. noise ~columns:6 ~rows:5 x y 0) +. (0.25 *. noise ~columns:13 ~rows:11 x y 1));
      dirt = every_pixel (fun x y -> noise ~columns:4 ~rows:4 x y 2);
      luck =
        Iarray.init (tube_columns * tube_rows) (fun i ->
          Unboxed.to_float (Noise.chance (i mod tube_columns) (i / tube_columns) (level + 3)))
    }
  ;;

  type cell = int

  let cell ~x ~y =
    let column = Noise.wrap x View.pattern_width * cell_width
    and row = (Noise.wrap y View.pattern_depth + 1) * cell_height in
    (row * width) + column
  ;;

  let[@inline] pixel cell ~dx ~dy = cell + (dy * width) + dx
  let blood t cell ~dx ~dy = Unboxed.Small_array.get t.blood (pixel cell ~dx ~dy)
  let dirt t cell ~dx ~dy = Unboxed.Small_array.get t.dirt (pixel cell ~dx ~dy)

  let luck t ~column ~row =
    Iarray.get
      t.luck
      ((Noise.wrap row tube_rows * tube_columns) + Noise.wrap column tube_columns)
  ;;
end :
sig
  type t

  val make : seed:int -> floor:int -> t

  (** A cell of the pattern. *)
  type cell

  (** The one for a place, as [Scene.place] gives it. *)
  val cell : x:int -> y:int -> cell
  [@@zero_alloc]

  (** From 0 to 1: the places with the most are the first to be stained. They are pixels from
      the corner of a cell, from [-cell_height] for [dy]. *)
  val blood : t -> cell -> dx:int -> dy:int -> float#
  [@@zero_alloc]

  val dirt : t -> cell -> dx:int -> dy:int -> float# [@@zero_alloc]

  (** From 0 to 1: the tubes with the least are the first to fail. *)
  val luck : t -> column:int -> row:int -> float
end)
