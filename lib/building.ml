(** Makes the levels that games are played on.

    Each floor starts as a rough layout, which only says where walls are. The rest is the
    same for all of them, and makes them good to run in:

    + {e connect} opens doors until there is a way between any two places;
    + {e shorten_ways} opens more, so that there is another way out of most places;
    + staircases go far from each other, then {e connect} again as they are in the way;
    + windows let players see each other through walls that they must walk around. *)

open struct
  (* A floor being made. *)
  type floor =
    { width : int;
      height : int;
      tiles : Level.tile array  (** Row by row. *)
    }

  let area floor = floor.width * floor.height

  let is_on floor ~x ~y = x >= 0 && x < floor.width && y >= 0 && y < floor.height

  let is_empty floor ~x ~y = is_on floor ~x ~y && floor.tiles.((y * floor.width) + x) = Empty

  let iter_neighbours floor i ~f =
    let x = i mod floor.width in
    if x > 0 then f (i - 1);
    if x < floor.width - 1 then f (i + 1);
    if i >= floor.width then f (i - floor.width);
    if i < area floor - floor.width then f (i + floor.width)
  ;;

  let between rng low high = Random.State.int_in_range rng ~min:low ~max:high

  let shuffle rng array =
    for i = 0 to Array.length array - 2 do
      ignore (Level.draw_nth ~rng array i : _)
    done
  ;;
end

(* What floors look like. They needn't care about doors. *)
open struct
  (* Cuts the floor in two, and each part again, until rooms are small. *)
  let rooms rng floor =
    let smallest = 3
    and largest = 7 in
    let rec cut ~x ~y ~w ~h =
      let along_x = w > h || (w = h && Random.State.bool rng) in
      let size = Int.max w h in
      if size > largest || (size > 2 * smallest && Random.State.int rng 3 = 0)
      then (
        let wall = between rng smallest (size - smallest - 1) in
        if along_x
        then (
          for y = y to y + h - 1 do
            floor.tiles.((y * floor.width) + x + wall) <- Wall
          done;
          cut ~x ~y ~w:wall ~h;
          cut ~x:(x + wall + 1) ~y ~w:(w - wall - 1) ~h)
        else (
          for x = x to x + w - 1 do
            floor.tiles.(((y + wall) * floor.width) + x) <- Wall
          done;
          cut ~x ~y ~w ~h:wall;
          cut ~x ~y:(y + wall + 1) ~w ~h:(h - wall - 1)))
    in
    cut ~x:0 ~y:0 ~w:floor.width ~h:floor.height
  ;;

  (* Cells with walls all around, which {!connect} turns into a maze. A few clearings are
     landmarks, and places to turn around in. *)
  let maze rng floor =
    Array.iteri
      (fun i _ ->
        let x = i mod floor.width
        and y = i / floor.width in
        if x mod 2 = 1 || y mod 2 = 1 then floor.tiles.(i) <- Wall)
      floor.tiles;
    for _ = 1 to area floor / 130 do
      let left = 2 * Random.State.int rng ((floor.width + 1) / 2)
      and top = 2 * Random.State.int rng ((floor.height + 1) / 2) in
      for y = top to Int.min (floor.height - 1) (top + 2) do
        for x = left to Int.min (floor.width - 1) (left + (2 * between rng 1 2)) do
          floor.tiles.((y * floor.width) + x) <- Empty
        done
      done
    done
  ;;

  (* Noise, where each cell then does as most of those around it, twice. What is off the map
     is noise too, or else there would always be a wall, or a way, along the edge. *)
  let cave rng floor =
    Array.iteri
      (fun i _ -> if Random.State.int rng 100 < 48 then floor.tiles.(i) <- Wall)
      floor.tiles;
    for _ = 1 to 2 do
      let before = Array.copy floor.tiles in
      Array.iteri
        (fun i _ ->
          let walls = ref 0 in
          for y = (i / floor.width) - 1 to (i / floor.width) + 1 do
            for x = (i mod floor.width) - 1 to (i mod floor.width) + 1 do
              let wall =
                if is_on floor ~x ~y
                then before.((y * floor.width) + x) = Wall
                else Random.State.bool rng
              in
              if wall then incr walls
            done
          done;
          floor.tiles.(i) <- (if !walls >= 5 then Wall else Empty))
        floor.tiles
    done
  ;;

  (* Long shelves, side by side, with gaps to slip through. *)
  let warehouse rng floor =
    let along_x = Random.State.bool rng in
    let length, breadth =
      if along_x then (floor.width, floor.height) else (floor.height, floor.width)
    in
    let rec shelves ~across =
      if across < breadth - 1
      then (
        let rec shelf ~along =
          if along < length
          then (
            let size = between rng 3 6 in
            for along = along to Int.min (length - 1) (along + size - 1) do
              let x, y = if along_x then (along, across) else (across, along) in
              floor.tiles.((y * floor.width) + x) <- Wall
            done;
            shelf ~along:(along + size + between rng 1 2))
        in
        shelf ~along:(between rng 0 2);
        shelves ~across:(across + between rng 2 3))
    in
    shelves ~across:(between rng 1 2)
  ;;
end

(* What makes them good to run in. *)
open struct
  (* Opens the thinnest walls between parts that aren't connected yet, at random among
     those as thin, until all are. Only staircases can prevent it, as nobody can walk past
     one without taking it. *)
  let connect rng floor =
    let area = area floor in
    if not (Array.mem Level.Empty floor.tiles)
    then floor.tiles.(Random.State.int rng area) <- Empty;
    (* From all parts at once, how to get to each wall from the nearest one. *)
    let part = Array.make area (-1)
    and from = Array.make area (-1)
    and distance = Array.make area 0
    and queue = Queue.create () in
    let spread ~into =
      while not (Queue.is_empty queue) do
        let i = Queue.pop queue in
        iter_neighbours floor i ~f:(fun next ->
          if part.(next) < 0 && floor.tiles.(next) = into
          then (
            part.(next) <- part.(i);
            from.(next) <- i;
            distance.(next) <- (if into = Wall then distance.(i) + 1 else 0);
            Queue.push next queue))
      done
    in
    Array.iteri
      (fun i tile ->
        if tile = Level.Empty && part.(i) < 0
        then (
          part.(i) <- i;
          Queue.push i queue;
          spread ~into:Empty))
      floor.tiles;
    Array.iteri (fun i part -> if part >= 0 then Queue.push i queue) part;
    spread ~into:Wall;
    (* Where two parts meet, thinnest wall first. *)
    let meetings = ref [] in
    Array.iteri
      (fun i _ ->
        iter_neighbours floor i ~f:(fun j ->
          if j > i && part.(i) >= 0 && part.(j) >= 0 && part.(i) <> part.(j)
          then meetings := (i, j) :: !meetings))
      part;
    let meetings = Array.of_list !meetings in
    shuffle rng meetings;
    Array.stable_sort
      (fun (a, b) (c, d) ->
        Int.compare (distance.(a) + distance.(b)) (distance.(c) + distance.(d)))
      meetings;
    let joined = Array.init area Fun.id in
    let rec root i =
      if joined.(i) = i
      then i
      else (
        joined.(i) <- joined.(joined.(i));
        root joined.(i))
    in
    let rec dig i =
      if floor.tiles.(i) = Wall
      then (
        floor.tiles.(i) <- Empty;
        dig from.(i))
    in
    Array.iter
      (fun (i, j) ->
        let a = root part.(i)
        and b = root part.(j) in
        if a <> b
        then (
          joined.(a) <- b;
          dig i;
          dig j))
      meetings
  ;;

  (* The walls with a free cell on both sides, in no particular order. A pillar has two such
     pairs of sides. *)
  let thin_walls rng floor =
    let between_free_cells i ~along_x =
      let x = i mod floor.width
      and y = i / floor.width in
      let dx, dy = if along_x then (1, 0) else (0, 1) in
      if floor.tiles.(i) = Wall
         && is_empty floor ~x:(x - dx) ~y:(y - dy)
         && is_empty floor ~x:(x + dx) ~y:(y + dy)
      then (
        let step = (dy * floor.width) + dx in
        Some (i, i - step, i + step))
      else None
    in
    let walls =
      Seq.init (2 * area floor) (fun i -> between_free_cells (i / 2) ~along_x:(i mod 2 = 0))
      |> Seq.filter_map Fun.id
      |> Array.of_seq
    in
    shuffle rng walls;
    walls
  ;;

  (* Opens a wall if one has to walk more than [far] cells to get to its other side. This
     makes loops: a floor without any is a trap, as the first zombie in the way ends the
     game. Short ones would only make it empty. *)
  let shorten_ways rng ~far floor =
    (* The last search that came by each cell. *)
    let seen = Array.make (area floor) 0
    and searches = ref 0 in
    let is_far start goal =
      incr searches;
      let mark = !searches in
      let queue = Queue.create () in
      let rec search () =
        match Queue.take_opt queue with
        | None -> true
        | Some (_, distance) when distance >= far -> true
        | Some (i, distance) ->
          iter_neighbours floor i ~f:(fun next ->
            if seen.(next) <> mark && floor.tiles.(next) = Empty
            then (
              seen.(next) <- mark;
              Queue.push (next, distance + 1) queue));
          seen.(goal) <> mark && search ()
      in
      seen.(start) <- mark;
      Queue.push (start, 0) queue;
      search ()
    in
    let open_walls () =
      Array.fold_left
        (fun opened (wall, side, other_side) ->
          let is_far = is_far side other_side in
          if is_far then floor.tiles.(wall) <- Empty;
          opened || is_far)
        false
        (thin_walls rng floor)
    in
    (* Opening a wall can make another one thin. *)
    while open_walls () do
      ()
    done
  ;;

  let add_windows rng ~probability floor =
    Array.iter
      (fun (wall, _, _) ->
        if Random.State.float rng 1. < probability then floor.tiles.(wall) <- Glass)
      (thin_walls rng floor)
  ;;

  (* Opens walls until there are [count] free cells, all connected. *)
  let make_room floor ~count =
    let free = Queue.create () in
    Array.iteri (fun i tile -> if tile = Level.Empty then Queue.push i free) floor.tiles;
    let missing = ref (count - Queue.length free) in
    while !missing > 0 do
      iter_neighbours floor (Queue.pop free) ~f:(fun next ->
        if !missing > 0 && floor.tiles.(next) = Wall
        then (
          floor.tiles.(next) <- Empty;
          decr missing;
          Queue.push next free))
    done
  ;;
end

(* Staircases. One goes up from (x, y) to (x, y) on the floor above, next to which another
   goes down from (x, y + 1) to (x, y + 1). *)
open struct
  let distance (x, y) (x', y') = Int.max (abs (x - x')) (abs (y - y'))

  (* As no two staircases of a floor touch each other, even by a corner, they can't cut it
     in two. Nor can one be where another leads, which is always next to one. *)
  let fits stairs step = List.for_all (fun other -> distance step other > 1) stairs

  (* How good a place is for a staircase: far from others, and not dug in a wall. *)
  let score floor stairs ~step ~landing =
    let nearest =
      List.fold_left (fun nearest other -> Int.min nearest (distance step other)) 12 stairs
    in
    let dug (x, y) = if is_empty floor ~x ~y then 0 else 4 in
    nearest - dug step - dug landing
  ;;

  (* Adds [count] staircases between two floors, or as many as there is room for. *)
  let add_staircases rng ~count (floor, stairs) (floor_above, stairs_above) =
    let { width; height; _ } = floor in
    let places = Array.init (width * (height - 1)) (fun i -> (i mod width, i / width)) in
    let place (x, y) = ((x, y), (x, y + 1)) in
    let rec find_best i ~tries best =
      if tries = 0 || i = Array.length places
      then best
      else (
        let up, down = place (Level.draw_nth ~rng places i) in
        if fits !stairs up && fits !stairs_above down
        then (
          let score =
            score floor !stairs ~step:up ~landing:down
            + score floor_above !stairs_above ~step:down ~landing:up
          in
          let best =
            match best with
            | Some (best_score, _) when best_score >= score -> best
            | Some _ | None -> Some (score, (up, down))
          in
          find_best (i + 1) ~tries:(tries - 1) best)
        else find_best (i + 1) ~tries best)
    in
    let build floor stairs ~step ~landing tile =
      let index (x, y) = (y * width) + x in
      floor.tiles.(index step) <- tile;
      floor.tiles.(index landing) <- Level.Empty;
      stairs := step :: !stairs
    in
    let rec add count =
      if count > 0
      then (
        match find_best 0 ~tries:20 None with
        | None -> ()
        | Some (_, (up, down)) ->
          build floor stairs ~step:up ~landing:down Stairs_up;
          build floor_above stairs_above ~step:down ~landing:up Stairs_down;
          add (count - 1))
    in
    (* A corridor can't go around a staircase. *)
    if width > 1 then add count
  ;;
end

(** Always terminates. All the empty cells of a floor are connected, without taking any
    staircase, and every staircase is next to one and leads to one. The ground floor has at
    least [max_player_count] of them. If there is no room for all the staircases asked for,
    there are fewer. *)
let generate ~rng rules =
  let far = 14 in
  let config = Rules.config rules in
  let { Game_t.width; height; number_of_floor; max_player_count; _ } = config in
  let styles = [| `Rooms; `Maze; `Cave; `Warehouse |] in
  shuffle rng styles;
  let floors =
    Array.init number_of_floor (fun z ->
      let floor = { width; height; tiles = Array.make (width * height) Level.Empty } in
      let style =
        match config.map with
        | `Mixed -> styles.(z mod Array.length styles)
        | (`Rooms | `Maze | `Cave | `Warehouse | `Open) as style -> style
      in
      (match style with
       | `Rooms -> rooms rng floor
       | `Maze -> maze rng floor
       | `Cave -> cave rng floor
       | `Warehouse -> warehouse rng floor
       | `Open -> ());
      connect rng floor;
      shorten_ways rng ~far floor;
      (style, floor, ref []))
  in
  for z = 0 to number_of_floor - 2 do
    let _, floor, stairs = floors.(z)
    and _, floor_above, stairs_above = floors.(z + 1) in
    let count =
      if z = 0
      then Int.min config.staircases_per_floor ((width * height) - max_player_count)
      else config.staircases_per_floor
    in
    add_staircases rng ~count (floor, stairs) (floor_above, stairs_above)
  done;
  Array.iteri
    (fun z (style, floor, _) ->
      connect rng floor;
      if z = 0 then make_room floor ~count:max_player_count;
      match style with
      | `Cave -> ()
      | `Rooms | `Maze | `Warehouse | `Open ->
        add_windows rng ~probability:config.window_probability floor)
    floors;
  Level.init ~width ~height ~floors:number_of_floor (fun { x; y; z } ->
    let _, floor, _ = floors.(z) in
    floor.tiles.((y * width) + x))
;;
