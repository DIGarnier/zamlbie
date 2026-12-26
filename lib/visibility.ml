(** What a player can see, by casting shadows. Around them are four quadrants. In each, rows
    of cells are looked at from the nearest to the furthest, keeping only what is not in the
    shadow of an earlier row.

    A wall hides what is behind its whole square. A cell is seen if a straight line reaches
    its middle. A wall is seen if any of it is reached, so that walls have no holes, and if
    some ground next to it is seen too. Two players at the same distance either both see each
    other or neither does, whatever the walls. *)

open struct
  type kind =
    | Clear
    | Window  (** Seen through, but not as far. *)
    | Solid

  let[@zero_alloc] kind_of : Level.tile -> kind = function
    | Wall | Outside -> Solid
    | Glass -> Window
    | Empty | Shelf | Stairs_up | Stairs_down | Generator | Exit -> Clear
  ;;
end

include (struct
  (* Cells are numbered on a window centred on the player, as large as a view. *)
  let reach = View.max_offset
  let stride = (2 * reach) + 1

  type t =
    { (* [marks.(cell)] is [seen] if the cell is visible in the current scan, [seen + 1] if
         it was also claimed, and [seen + 2] if it was also occupied; anything lower is from
         older scans. *)
      marks : int array;
      mutable seen : int;
      (* The visible cells are [cells.(0) .. cells.(count - 1)]. *)
      cells : int array;
      mutable count : int;
      mutable from_x : int;
      mutable from_y : int
    }

  let create () =
    { marks = Array.make (stride * stride) 0;
      seen = 0;
      cells = Array.make (stride * stride) 0;
      count = 0;
      from_x = 0;
      from_y = 0
    }
  ;;

  let[@inline] [@zero_alloc] x_of_cell t cell = t.from_x + (cell mod stride) - reach
  let[@inline] [@zero_alloc] y_of_cell t cell = t.from_y + (cell / stride) - reach

  let[@inline] [@zero_alloc] show t ~dx ~dy =
    let cell = ((dy + reach) * stride) + dx + reach in
    if t.marks.(cell) < t.seen
    then (
      t.marks.(cell) <- t.seen;
      t.cells.(t.count) <- cell;
      t.count <- t.count + 1)
  ;;

  (* Directions are slopes: how many columns to the side for one row further. They are
     counted in parts of 1 that all the numbers up to 22 divide, so they are exact. *)
  let one = 232_792_560
  let () = assert ((2 * reach) + 1 <= 22)

  (* The slopes that touch the square of a cell: from its nearest or its furthest corner,
     whichever is more to the side. Twice the distances, to stay with whole numbers. *)
  let[@inline] [@zero_alloc] left_of ~row ~column =
    let side = (2 * column) - 1 in
    side * (one / if side > 0 then (2 * row) + 1 else (2 * row) - 1)
  ;;

  let[@inline] [@zero_alloc] right_of ~row ~column =
    let side = (2 * column) + 1 in
    side * (one / if side > 0 then (2 * row) - 1 else (2 * row) + 1)
  ;;

  (* Between two cells that differ, what lets less light through has its whole square. *)
  let[@inline] [@zero_alloc] border ~row ~column before kind =
    match (before, kind) with
    | Solid, _ | Window, Clear -> right_of ~row ~column:(column - 1)
    | (Clear | Window), _ -> left_of ~row ~column
  ;;

  (* [sight] is how far one sees, in half cells. *)
  let[@inline] [@zero_alloc] is_near ~sight ~row ~column =
    sight >= 0 && 4 * ((row * row) + (column * column)) <= sight * sight
  ;;

  let[@inline] [@zero_alloc] dx_of ~quadrant ~row ~column =
    match quadrant with
    | 0 | 1 -> column
    | 2 -> row
    | _ -> -row
  ;;

  let[@inline] [@zero_alloc] dy_of ~quadrant ~row ~column =
    match quadrant with
    | 0 -> row
    | 1 -> -row
    | _ -> column
  ;;

  (* With the edge around it. *)
  let[@inline] [@zero_alloc] is_on_map t (level : Level.t) ~dx ~dy =
    let x = t.from_x + dx
    and y = t.from_y + dy in
    x >= -1 && y >= -1 && x <= level.width && y <= level.height
  ;;

  let[@inline] [@zero_alloc] kind_at t level ~z ~dx ~dy =
    kind_of (Level.get level ~x:(t.from_x + dx) ~y:(t.from_y + dy) ~z)
  ;;

  (* Diagonals are in two quadrants, each looking past the cell on its side: one can't see
     between two walls that touch by a corner. *)
  let[@inline] [@zero_alloc] is_behind_corner t level ~z ~quadrant ~row ~column =
    abs column = row
    &&
    let column = if column > 0 then column - 1 else column + 1 in
    let dx = dx_of ~quadrant ~row ~column
    and dy = dy_of ~quadrant ~row ~column in
    kind_at t level ~z ~dx ~dy = Solid
  ;;

  (* What is seen between two slopes, from this row on. *)
  let[@zero_alloc] rec scan_rows t level ~z ~quadrant ~sight ~row ~left ~right =
    (* Walls are seen one cell further, so that they are around all the ground seen. *)
    if left < right && row <= reach && 2 * row <= sight + 3
    then (
      let[@inline] scan_behind kind ~left ~right =
        match kind with
        | Solid -> ()
        | Clear -> scan_rows t level ~z ~quadrant ~sight ~row:(row + 1) ~left ~right
        | Window ->
          scan_rows t level ~z ~quadrant ~sight:(sight - 2) ~row:(row + 1) ~left ~right
      in
      let before = ref Solid
      and start = ref left in
      for column = -row to row do
        let dx = dx_of ~quadrant ~row ~column
        and dy = dy_of ~quadrant ~row ~column in
        if left_of ~row ~column < right
           && right_of ~row ~column > left
           && is_on_map t level ~dx ~dy
        then (
          let kind = kind_at t level ~z ~dx ~dy in
          let slope = column * (one / row) in
          let is_seen =
            match kind with
            | Solid | Window -> is_near ~sight:(sight + 3) ~row ~column
            | Clear ->
              is_near ~sight:(sight + 1) ~row ~column
              && slope >= left
              && slope <= right
              && not (is_behind_corner t level ~z ~quadrant ~row ~column)
          in
          if is_seen then show t ~dx ~dy;
          if kind <> !before
          then (
            let border = Int.max left (border ~row ~column !before kind) in
            scan_behind !before ~left:!start ~right:(Int.min right border);
            before := kind;
            start := border))
      done;
      scan_behind !before ~left:!start ~right)
  ;;

  let[@zero_alloc] is_by_ground t level ~z ~dx ~dy =
    let found = ref false in
    for y = Int.max (-reach) (dy - 1) to Int.min reach (dy + 1) do
      for x = Int.max (-reach) (dx - 1) to Int.min reach (dx + 1) do
        if t.marks.(((y + reach) * stride) + x + reach) = t.seen
           && kind_at t level ~z ~dx:x ~dy:y = Clear
        then found := true
      done
    done;
    !found
  ;;

  (* What stands far from all the ground seen would seem to float in the dark. *)
  let[@zero_alloc] forget_lone_walls t level ~z =
    for i = 0 to t.count - 1 do
      let cell = t.cells.(i) in
      let dx = (cell mod stride) - reach
      and dy = (cell / stride) - reach in
      if kind_at t level ~z ~dx ~dy <> Clear && not (is_by_ground t level ~z ~dx ~dy)
      then t.marks.(cell) <- 0
    done
  ;;

  let[@zero_alloc] scan t level ~(from : Level.pos) ~radius =
    t.seen <- t.seen + 3;
    t.count <- 0;
    t.from_x <- from.x;
    t.from_y <- from.y;
    show t ~dx:0 ~dy:0;
    for quadrant = 0 to 3 do
      scan_rows t level ~z:from.z ~quadrant ~sight:radius ~row:1 ~left:(-one) ~right:one
    done;
    forget_lone_walls t level ~z:from.z
  ;;

  (* Raises the mark of a cell if it is visible and has a lower one. *)
  let[@inline] [@zero_alloc] raise_mark t ~x ~y mark =
    let dx = x - t.from_x
    and dy = y - t.from_y in
    dx >= -reach
    && dy >= -reach
    && dx <= reach
    && dy <= reach
    &&
    let cell = ((dy + reach) * stride) + dx + reach in
    t.marks.(cell) >= t.seen
    && t.marks.(cell) < mark
    && (t.marks.(cell) <- mark;
        true)
  ;;

  let[@zero_alloc] claim t ~x ~y = raise_mark t ~x ~y (t.seen + 1)
  let[@zero_alloc] occupy t ~x ~y = raise_mark t ~x ~y (t.seen + 2)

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
  (** Working memory. Not thread-safe: each match owns its
      own. *)
  type t

  val create : unit -> t

  (** [scan t level ~from ~radius] finds the cells visible from [from], replacing
      the result of the previous scan. [radius] is in half cells. The map's outer
      edge, one cell around it, is visible too. Nothing further than
      [View.max_offset] is. *)
  val scan : t -> Level.t -> from:Level.pos -> radius:int -> unit
  [@@zero_alloc]

  (** [claim t ~x ~y] is true if the cell is visible and is being claimed for the
      first time since the last scan. It lets several things that are on the ground of one
      cell settle which of them is shown. *)
  val claim : t -> x:int -> y:int -> bool
  [@@zero_alloc]

  (** The same for those who stand there, whatever is under them. All the claims must be made
      before. *)
  val occupy : t -> x:int -> y:int -> bool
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
