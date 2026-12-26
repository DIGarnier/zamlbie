(** What a player can see: 32 rays are cast around them, each running out of
    energy with distance and stopped by walls. Windows only slow rays down. *)

include (struct
  let ray_count = 32

  (* Cells are numbered on a window centred on the player, as large as a view. *)
  let reach = View.max_offset
  let stride = (2 * reach) + 1

  (* A ray advances by half a cell at a time. In [reach + 1] diagonals it is out of
     the window in any direction. *)
  let ray_length = 1 + int_of_float (Float.ceil (2. *. Float.sqrt 2. *. float (reach + 1)))

  (* Rays all start from the player, so the cells they cross are the same for
     everyone: ray [r] crosses [rays.(r * ray_length)] and those that follow, up to
     [out_of_view]. *)
  type t =
    { rays : int array;
      (* [marks.(cell)] is [seen] if the cell is visible in the current scan and
         [seen + 1] if it was also claimed; anything lower is from older scans. *)
      marks : int array;
      mutable seen : int;
      (* The visible cells are [cells.(0) .. cells.(count - 1)]. *)
      cells : int array;
      mutable count : int;
      mutable from_x : int;
      mutable from_y : int
    }

  let out_of_view = -1

  let create () =
    let cell_crossed i =
      let angle = 2. *. Float.pi *. float (i / ray_length) /. float ray_count in
      let distance = 0.5 *. float (i mod ray_length) in
      let along f = int_of_float (Float.round (distance *. f angle)) in
      let dx = along cos
      and dy = along sin in
      if abs dx > reach || abs dy > reach
      then out_of_view
      else ((dy + reach) * stride) + dx + reach
    in
    { rays = Array.init (ray_count * ray_length) cell_crossed;
      marks = Array.make (stride * stride) 0;
      seen = 0;
      cells = Array.make (stride * stride) 0;
      count = 0;
      from_x = 0;
      from_y = 0
    }
  ;;

  let[@inline] [@zero_alloc] x_of_cell t cell = t.from_x + (cell mod stride) - reach
  let[@inline] [@zero_alloc] y_of_cell t cell = t.from_y + (cell / stride) - reach

  let[@zero_alloc] scan t level ~(from : Level.pos) ~radius =
    t.seen <- t.seen + 2;
    t.count <- 0;
    let { Level.x; y; z } = from in
    t.from_x <- x;
    t.from_y <- y;
    for ray = 0 to ray_count - 1 do
      let i = ref (ray * ray_length) in
      let energy = ref radius in
      while !energy >= 0 do
        let cell = t.rays.(!i) in
        let x = x_of_cell t cell
        and y = y_of_cell t cell in
        if cell = out_of_view
           || x < -1
           || y < -1
           || x > level.Level.width
           || y > level.height
        then energy := -1 (* A straight ray never comes back. *)
        else (
          if t.marks.(cell) < t.seen
          then (
            t.marks.(cell) <- t.seen;
            t.cells.(t.count) <- cell;
            t.count <- t.count + 1);
          (match Level.get level ~x ~y ~z with
           | Wall -> energy := -1
           | Glass -> energy := if !energy > 1 then !energy - 2 else -1
           (* A ray can run along the edge of the map. *)
           | Empty | Shelf | Stairs_up | Stairs_down | Generator | Exit | Outside ->
             energy := !energy - 1);
          incr i)
      done
    done
  ;;

  let[@zero_alloc] claim t ~x ~y =
    let dx = x - t.from_x
    and dy = y - t.from_y in
    dx >= -reach
    && dy >= -reach
    && dx <= reach
    && dy <= reach
    &&
    let cell = ((dy + reach) * stride) + dx + reach in
    t.marks.(cell) = t.seen
    && (t.marks.(cell) <- t.seen + 1;
        true)
  ;;

  let max_cells = stride * stride

  let[@zero_alloc] rec next_unclaimed t i =
    if i >= t.count
    then -1
    else if t.marks.(t.cells.(i)) = t.seen
    then i
    else next_unclaimed t (i + 1)
  ;;

  let[@zero_alloc] cell_x t i = x_of_cell t t.cells.(i)
  let[@zero_alloc] cell_y t i = y_of_cell t t.cells.(i)
end :
sig
  (** Precomputed rays and working memory. Not thread-safe: each match owns its
      own. *)
  type t

  val create : unit -> t

  (** [scan t level ~from ~radius] finds the cells visible from [from], replacing
      the result of the previous scan. The map's outer edge, one cell around it,
      is visible too. Nothing further than [View.max_offset] is. *)
  val scan : t -> Level.t -> from:Level.pos -> radius:int -> unit
  [@@zero_alloc]

  (** [claim t ~x ~y] is true if the cell is visible and is being claimed for the
      first time since the last scan. It lets several things standing on one cell
      settle which of them is shown. *)
  val claim : t -> x:int -> y:int -> bool
  [@@zero_alloc]

  (** The most cells a scan can find. *)
  val max_cells : int

  (** [next_unclaimed t i] is the first visible cell that nobody claimed from the
      [i]th on, or -1. *)
  val next_unclaimed : t -> int -> int
  [@@zero_alloc]

  (** The position of the [i]th visible cell. *)
  val cell_x : t -> int -> int
  [@@zero_alloc]

  val cell_y : t -> int -> int
  [@@zero_alloc]
end)
