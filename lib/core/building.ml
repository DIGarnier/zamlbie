(** Makes the levels that games are played on.

    Each floor starts as a rough layout, which only says where walls are. The rest is the
    same for all of them, and makes them good to run in:

    + {e connect} opens doors until there is a way between any two places;
    + staircases, exits and generators go far from each other, then {e connect} again as
      they are in the way;
    + {e shorten_ways} opens more doors, so that there is another way out of most places;
    + {e connect_without_light} does for zombies, who can't go near open exits;
    + windows let players see each other through walls that they must walk around;
    + shelves go in doorways, for humans to block them. *)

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

  let[@inline] iter_neighbours floor i ~f =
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
     those as thin, until all are. Only staircases and other things can prevent it. *)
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
      if is_empty floor ~x:(x - dx) ~y:(y - dy)
         && is_empty floor ~x:(x + dx) ~y:(y + dy)
      then (
        let step = (dy * floor.width) + dx in
        Some (i, i - step, i + step))
      else None
    in
    let walls = ref [] in
    for i = area floor - 1 downto 0 do
      if floor.tiles.(i) = Wall
      then (
        let add wall = walls := wall :: !walls in
        Option.iter add (between_free_cells i ~along_x:false);
        Option.iter add (between_free_cells i ~along_x:true))
    done;
    let walls = Array.of_list !walls in
    shuffle rng walls;
    walls
  ;;

  (* Opens a wall if one has to walk more than [far] cells to get to its other side. This
     makes loops: a floor without any is a trap, as the first zombie in the way ends the
     game. Short ones would only make it empty. *)
  let shorten_ways rng ~far floor =
    (* The last search that came by each cell, and those to go on from: up to [until], they
       are as far as each other. *)
    let seen = Array.make (area floor) 0
    and searches = ref 0
    and queue = Array.make (area floor) 0
    and last = ref 0 in
    let come_by next =
      if seen.(next) <> !searches && floor.tiles.(next) = Empty
      then (
        seen.(next) <- !searches;
        queue.(!last) <- next;
        incr last)
    in
    let is_far start goal =
      incr searches;
      let rec search ~from ~until ~distance =
        if from = until
        then until = !last || distance + 1 >= far || search ~from ~until:!last ~distance:(distance + 1)
        else (
          iter_neighbours floor queue.(from) ~f:come_by;
          seen.(goal) <> !searches && search ~from:(from + 1) ~until ~distance)
      in
      seen.(start) <- !searches;
      queue.(0) <- start;
      last := 1;
      search ~from:0 ~until:1 ~distance:0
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

  (* Windows are as long as the walls they are in let them, up to a few cells. Many small ones
     would cut walls in bits: a maze could hardly be read. *)
  let add_windows rng ~probability floor =
    let longest = 4 in
    let ways = Hashtbl.create 64 in
    Array.iter
      (fun (wall, side, _) -> Hashtbl.replace ways (wall, wall - side) ())
      (thin_walls rng floor);
    (* Walls that go one way, those of a row or of a column after the others. *)
    let add ~across ~lines ~length ~cell =
      for line = 0 to lines - 1 do
        let is_thin along =
          along < length && Hashtbl.mem ways (cell ~line ~along, across)
        in
        let rec look along =
          if along < length
          then (
            let rec until along = if is_thin along then until (along + 1) else along in
            let until = until along in
            cut along ~until;
            look (until + 1))
        and cut along ~until =
          if along < until
          then (
            let size = Int.min (until - along) (between rng 2 longest) in
            let likely = if size = 1 then probability *. probability else probability in
            if Random.State.float rng 1. < likely
            then
              for along = along to along + size - 1 do
                floor.tiles.(cell ~line ~along) <- Glass
              done;
            cut (along + size) ~until)
        in
        look 0
      done
    in
    let { width; height; _ } = floor in
    add ~across:width ~lines:height ~length:width ~cell:(fun ~line ~along ->
      (line * width) + along);
    add ~across:1 ~lines:width ~length:height ~cell:(fun ~line ~along ->
      (along * width) + line)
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

(* What there is on floors besides walls. [taken] is where such things already are. *)
open struct
  let distance (x, y) (x', y') = Int.max (abs (x - x')) (abs (y - y'))

  (* Nobody can walk past these things, but as no two of them touch each other, even by a
     corner, they can't cut a floor in two. *)
  let fits taken place = List.for_all (fun other -> distance place other > 1) taken

  let nearest place others ~up_to =
    List.fold_left (fun least other -> Int.min least (distance place other)) up_to others
  ;;

  (* How good a place is: far from other things, and not dug in a wall. Being far from those
     that are [alike] matters the most: two generators or exits side by side are like one. *)
  let score ?(alike = []) floor taken ((x, y) as place) =
    let score = nearest place taken ~up_to:12 + (3 * nearest place alike ~up_to:20) in
    if is_empty floor ~x ~y then score else score - 4
  ;;

  (* The best of a few places drawn at random, among those that [score] doesn't refuse. *)
  let find_place rng places ~score =
    let rec go i ~tries best =
      if tries = 0 || i = Array.length places
      then Option.map snd best
      else (
        let place = Level.draw_nth ~rng places i in
        match (score place, best) with
        | None, _ -> go (i + 1) ~tries best
        | Some score, Some (best_score, _) when best_score >= score ->
          go (i + 1) ~tries:(tries - 1) best
        | Some score, _ -> go (i + 1) ~tries:(tries - 1) (Some (score, place)))
    in
    go 0 ~tries:20 None
  ;;

  (* Those that are like that, row by row. *)
  let places_where floor f =
    let places = ref [] in
    for y = floor.height - 1 downto 0 do
      for x = floor.width - 1 downto 0 do
        if f (x, y) then places := (x, y) :: !places
      done
    done;
    Array.of_list !places
  ;;

  let set floor (x, y) tile = floor.tiles.((y * floor.width) + x) <- tile

  (* Digs next to it if there are only walls. *)
  let open_a_side rng floor (x, y) =
    let sides =
      List.filter
        (fun (x, y) -> is_on floor ~x ~y)
        [ (x - 1, y); (x + 1, y); (x, y - 1); (x, y + 1) ]
    in
    if not (List.exists (fun (x, y) -> is_empty floor ~x ~y) sides)
    then set floor (List.nth sides (Random.State.int rng (List.length sides))) Empty
  ;;

  (* Adds a staircase between two floors, if there is room for it: up from a cell, and down
     from the one above. *)
  let add_staircase rng (floor, taken) (floor_above, taken_above) =
    let places = places_where floor (fun _ -> true) in
    let score place =
      if fits !taken place && fits !taken_above place
      then Some (score floor !taken place + score floor_above !taken_above place)
      else None
    in
    match find_place rng places ~score with
    | None -> ()
    | Some place ->
      set floor place Stairs_up;
      set floor_above place Stairs_down;
      open_a_side rng floor place;
      open_a_side rng floor_above place;
      taken := place :: !taken;
      taken_above := place :: !taken_above
  ;;

  (* Nobody can walk across a staircase. In a corridor, the best would often be to take it, then
     to come back: this digs a way around, between all of the sides that are open. *)
  let rec go_around_stairs floor =
    let before = Array.copy floor.tiles in
    let is_open (x, y) = is_on floor ~x ~y && is_empty floor ~x ~y in
    let dig_one_of ways =
      let walls way = List.length (List.filter (fun cell -> not (is_open cell)) way) in
      List.filter (List.for_all (fun (x, y) -> is_on floor ~x ~y)) ways
      |> List.sort (fun a b -> Int.compare (walls a) (walls b))
      |> List.hd
      |> List.iter (fun cell -> set floor cell Empty)
    in
    Array.iteri
      (fun i tile ->
        match (tile : Level.tile) with
        | Stairs_up | Stairs_down ->
          let x = i mod floor.width
          and y = i / floor.width in
          let along d = [ (x + d, y - 1); (x + d, y); (x + d, y + 1) ]
          and across d = [ (x - 1, y + d); (x, y + d); (x + 1, y + d) ] in
          let is_open_across () = is_open (x, y - 1) && is_open (x, y + 1) in
          if is_open_across () then dig_one_of [ along (-1); along 1 ];
          if is_open (x - 1, y) && is_open (x + 1, y)
          then (
            dig_one_of [ across (-1); across 1 ];
            (* It may have opened the other side. *)
            if is_open_across () then dig_one_of [ along (-1); along 1 ]);
          List.iter
            (fun (dx, dy) ->
              if is_open (x + dx, y) && is_open (x, y + dy) then set floor (x + dx, y + dy) Empty)
            [ (-1, -1); (-1, 1); (1, -1); (1, 1) ]
        | Empty | Shelf | Wall | Glass | Generator | Exit | Outside -> ())
      before;
    (* What was dug may be next to another one. *)
    if floor.tiles <> before then go_around_stairs floor
  ;;

  (* Adds something that is used from the cells next to it. [dug] is how many walls have to go
     for that. *)
  let add_object ?(dug = fun _ -> 0) rng (floor, taken) places tile =
    let alike = List.filter (fun (x, y) -> floor.tiles.((y * floor.width) + x) = tile) !taken in
    let score place =
      if fits !taken place
      then Some (score floor !taken place ~alike - (2 * dug place))
      else None
    in
    match find_place rng places ~score with
    | None -> ()
    | Some place ->
      set floor place tile;
      taken := place :: !taken;
      open_a_side rng floor place
  ;;

  let add_exit rng ((floor, _) as on) =
    let is_on_edge (x, y) =
      x = 0 || y = 0 || x = floor.width - 1 || y = floor.height - 1
    in
    add_object rng on (places_where floor is_on_edge) Exit
  ;;

  (* The cells that daylight reaches when the exits are open. *)
  let lit_cells floor =
    let level =
      Level.init ~width:floor.width ~height:floor.height ~floors:1 (fun { x; y; _ } ->
        floor.tiles.((y * floor.width) + x))
    in
    let exits = Iarray.to_list (Level.find_all level Exit) in
    let from_exits = Level.distances level exits ~up_to:Rules.daylight in
    let is_lit i =
      let x = i mod floor.width
      and y = i / floor.width in
      floor.tiles.(i) = Empty && Level.distance level from_exits ~x ~y ~z:0 < Level.far
    in
    List.filter is_lit (List.init (area floor) Fun.id)
  ;;

  (* Zombies can't go through the light by the open exits. Opens doors for them to have
     another way, or else those behind it could be locked in. *)
  let connect_without_light rng floor =
    let lit = lit_cells floor in
    List.iter (fun i -> floor.tiles.(i) <- Level.Outside) lit;
    if Array.mem Level.Empty floor.tiles then connect rng floor;
    List.iter (fun i -> floor.tiles.(i) <- Level.Empty) lit
  ;;

  (* Humans walk around it, so there is free floor all around, but for the edge of the map. It
     is never in a corner, where it would only have two sides. *)
  let add_generator rng ((floor, taken) as on) =
    let is_corner (x, y) =
      (x = 0 || x = floor.width - 1) && (y = 0 || y = floor.height - 1)
    in
    let places = places_where floor (fun place -> not (is_corner place)) in
    let around (x, y) =
      List.concat_map
        (fun dy -> List.map (fun dx -> (x + dx, y + dy)) [ -1; 0; 1 ])
        [ -1; 0; 1 ]
      |> List.filter (fun (x', y') ->
        (x' <> x || y' <> y) && is_on floor ~x:x' ~y:y' && not (is_empty floor ~x:x' ~y:y'))
    in
    let before = !taken in
    add_object rng on places Generator ~dug:(fun place -> List.length (around place));
    match !taken with
    | place :: others when others == before ->
      List.iter (fun cell -> set floor cell Empty) (around place)
    | _ -> ()
  ;;

  (* Shelves go where they are the most useful: between two walls, or else anywhere. They
     don't take the last places that players can start from, and are of no use in the light,
     where zombies don't go. *)
  let add_shelves rng (floor, taken) ~count ~leaving =
    let is_free (x, y) = is_empty floor ~x ~y in
    let is_doorway (x, y) =
      let is_open dx dy = is_free (x + dx, y + dy) in
      match (is_open (-1) 0, is_open 1 0, is_open 0 (-1), is_open 0 1) with
      | true, true, false, false | false, false, true, true -> true
      | _ -> false
    in
    let lit = lit_cells floor in
    let places =
      places_where floor (fun ((x, y) as place) ->
        is_free place && not (List.mem ((y * floor.width) + x) lit))
    in
    let count = Int.min count (Array.length places + List.length lit - leaving) in
    let doorways = Array.of_list (List.filter is_doorway (Array.to_list places)) in
    let score place = if fits !taken place then Some (score floor !taken place) else None in
    for _ = 1 to count do
      let place =
        match find_place rng doorways ~score with
        | Some place -> Some place
        | None -> find_place rng places ~score
      in
      Option.iter
        (fun place ->
          set floor place Shelf;
          taken := place :: !taken)
        place
    done
  ;;
end

(** Always terminates. All the cells of a floor that are empty or have a shelf are
    connected, without taking any staircase. Staircases, generators and exits are all next to
    an empty cell, and each staircase leads to the one that goes back. There is a short way
    around those that are in the middle of one. The ground floor has at least
    [max_player_count] of them, all the exits, and there is at least one generator, on a
    floor that can be reached. If there is no room for all the staircases, generators and
    shelves asked for, there are fewer. *)
let generate ~rng rules =
  let far = 14 in
  let config = Rules.config rules in
  let { Game_t.width; height; number_of_floor; staircases_per_floor; _ } = config in
  let styles = [| `Rooms; `Maze; `Cave; `Warehouse |] in
  shuffle rng styles;
  let style z =
    match config.map with
    | `Mixed -> styles.(z mod Array.length styles)
    | (`Rooms | `Maze | `Cave | `Warehouse | `Open) as style -> style
  in
  let floors =
    Array.init number_of_floor (fun z ->
      let floor = { width; height; tiles = Array.make (width * height) Level.Empty } in
      (match style z with
       | `Rooms -> rooms rng floor
       | `Maze -> maze rng floor
       | `Cave -> cave rng floor
       | `Warehouse -> warehouse rng floor
       | `Open -> ());
      connect rng floor;
      (floor, ref []))
  in
  let add_staircases count =
    for _ = 1 to count do
      for z = 0 to number_of_floor - 2 do
        add_staircase rng floors.(z) floors.(z + 1)
      done
    done
  in
  (* First what the game can't do without. *)
  add_staircases (Int.min 1 staircases_per_floor);
  for _ = 1 to Rules.exits do
    add_exit rng floors.(0)
  done;
  let reachable = if staircases_per_floor = 0 then 1 else number_of_floor in
  let first = Random.State.int rng reachable in
  for i = 1 to Rules.generators rules do
    add_generator rng floors.((first + i) mod reachable)
  done;
  add_staircases (staircases_per_floor - 1);
  Array.iteri
    (fun z (floor, taken) ->
      connect rng floor;
      shorten_ways rng ~far floor;
      if z = 0 then make_room floor ~count:config.max_player_count;
      (* Each can make the others necessary: a door lets light in, and leaves thin walls. They
         only ever open walls, so it has an end. *)
      let rec settle () =
        let before = Array.copy floor.tiles in
        if z = 0 then connect_without_light rng floor;
        shorten_ways rng ~far floor;
        go_around_stairs floor;
        if floor.tiles <> before then settle ()
      in
      settle ();
      (match style z with
       | `Cave -> ()
       | `Rooms | `Maze | `Warehouse | `Open ->
         add_windows rng ~probability:config.window_probability floor);
      let leaving = if z = 0 then config.max_player_count else 0 in
      add_shelves rng (floor, taken) ~count:(Rules.shelves rules) ~leaving)
    floors;
  Level.init ~width ~height ~floors:number_of_floor (fun { x; y; z } ->
    let floor, _ = floors.(z) in
    floor.tiles.((y * width) + x))
;;
