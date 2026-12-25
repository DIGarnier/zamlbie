(** What a player can see: 32 rays are cast around them, each running out of
    energy with distance and stopped by walls. Windows only slow rays down. *)

include (struct
  let ray_count = 32

  (* Cells are numbered on a grid one cell larger than the map on every side, to
     include its outer edge. *)
  type t =
    { width : int;
      height : int;
      stride : int;
      (* Rays all start from the player, so the cells they cross are the same
         relative to any player: ray [r] crosses the offsets found at
         [r * ray_length .. (r + 1) * ray_length - 1]. *)
      ray_length : int;
      dx : int array;
      dy : int array;
      (* [marks.(cell)] is [seen] if the cell is visible in the current scan and
         [seen + 1] if it was also claimed; anything lower is from older scans. *)
      marks : int array;
      mutable seen : int;
      (* The visible cells are [cells.(0) .. cells.(count - 1)]. *)
      cells : int array;
      mutable count : int
    }

  let create rules =
    let config = Rules.config rules in
    let width = config.width
    and height = config.height in
    let ray_length = 1 + Int.max config.human_view_radius config.zombie_view_radius in
    let offsets along =
      Array.init (ray_count * ray_length) (fun i ->
        let angle = 2. *. Float.pi *. float (i / ray_length) /. float ray_count in
        let distance = 0.5 *. float (i mod ray_length) in
        int_of_float (Float.floor ((distance *. along angle) +. 0.5)))
    in
    let cell_count = (width + 2) * (height + 2) in
    { width;
      height;
      stride = width + 2;
      ray_length;
      dx = offsets cos;
      dy = offsets sin;
      marks = Array.make cell_count 0;
      seen = 0;
      cells = Array.make cell_count 0;
      count = 0
    }
  ;;

  let[@inline] cell t ~x ~y = ((y + 1) * t.stride) + x + 1

  let[@zero_alloc] scan t level ~(from : Level.pos) ~radius =
    t.seen <- t.seen + 2;
    t.count <- 0;
    let { Level.x = px; y = py; z } = from in
    let radius = if radius < t.ray_length then radius else t.ray_length - 1 in
    for ray = 0 to ray_count - 1 do
      let i = ref (ray * t.ray_length) in
      let energy = ref radius in
      while !energy >= 0 do
        let x = px + t.dx.(!i)
        and y = py + t.dy.(!i) in
        if x < -1 || y < -1 || x > t.width || y > t.height
        then energy := -1 (* Out of the map: a straight ray never comes back. *)
        else (
          let cell = cell t ~x ~y in
          if t.marks.(cell) < t.seen
          then (
            t.marks.(cell) <- t.seen;
            t.cells.(t.count) <- cell;
            t.count <- t.count + 1);
          (match Level.get level ~x ~y ~z with
           | Wall -> energy := -1
           | Glass -> energy := if !energy > 1 then !energy - 2 else -1
           | Empty | Stairs_up | Stairs_down | Outside ->
             energy := !energy - 1);
          incr i)
      done
    done
  ;;

  let claim t ~x ~y =
    x >= -1
    && y >= -1
    && x <= t.width
    && y <= t.height
    &&
    let cell = cell t ~x ~y in
    t.marks.(cell) = t.seen
    && (t.marks.(cell) <- t.seen + 1;
        true)
  ;;

  let fold_unclaimed t ~init ~f =
    let acc = ref init in
    for i = 0 to t.count - 1 do
      let cell = t.cells.(i) in
      if t.marks.(cell) = t.seen
      then acc := f !acc ~x:((cell mod t.stride) - 1) ~y:((cell / t.stride) - 1)
    done;
    !acc
  ;;
end :
sig
  (** Precomputed rays and working memory for one level. Not thread-safe: each
      match owns its own. *)
  type t

  val create : Rules.t -> t

  (** [scan t level ~from ~radius] finds the cells visible from [from], replacing
      the result of the previous scan. The map's outer edge, one cell around it,
      is visible too. The radius is capped to the largest one in the rules. *)
  val scan : t -> Level.t -> from:Level.pos -> radius:int -> unit

  (** [claim t ~x ~y] is true if the cell is visible and is being claimed for the
      first time since the last scan. It lets several things standing on one cell
      settle which of them is shown. *)
  val claim : t -> x:int -> y:int -> bool

  (** Folds over the visible cells nobody claimed, each exactly once. *)
  val fold_unclaimed : t -> init:'a -> f:('a -> x:int -> y:int -> 'a) -> 'a
end)
