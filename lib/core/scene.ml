(** What there is to draw around the player, whatever it is made from and however it is
    drawn: what the server just sent, how it differs from what it sent before, and what the
    player has seen since the game started.

    The server never tells where the player is. It says how far they went, which is enough to
    remember where things are, compared to where the player was first seen. *)

type ground =
  | Floor
  | Wall
  | Glass
  | Stairs_up
  | Stairs_down
  | Generator of { lamps : Sides.t }
  | Exit_closed
  | Exit_open
  | Daylight
  | Fuse_light
  | Flare_light
  | Shelf
  | Barricade of { planks : int }
  | Tracks of { freshness : int }

(** Positions are relative to the player, where they are now. *)
type character =
  { role : Game.role;
    is_blind : bool;  (** Only zombies are. *)
    x : int;
    y : int;
    (* Where they were in the scene before. The same as [x] and [y] if they did not move,
       or were not seen. *)
    from_x : int;
    from_y : int
  }

type sight =
  | Seen
  | Appears
  | Disappears
  | Unseen

(** How far from the player there can be something. *)
let reach = View.max_offset

open struct
  (* A cell, by floor, then by position from where the player was first seen. It is a single
     number, so that nothing is allocated to look for one. *)
  module Spot : sig
    type t : immediate

    val make : floor:int -> x:int -> y:int -> t [@@zero_alloc]
    val compare : t -> t -> int
  end = struct
    type t = int

    (* No map is as large, see [Rules]. In a browser numbers only have 32 bits. *)
    let furthest = 1 lsl 12
    let[@inline] make ~floor ~x ~y = (((floor * furthest) + y) * furthest) + x
    let compare = Int.compare
  end

  module Memory = Map.Make (Spot)
end

include (struct
  type t =
    { seed : int;
      decor : Decor.t;
      floor : int;
      (* Where the player is: they start somewhere in the pattern of lights and stains, as the
         server tells, and then only their moves are added. *)
      at_x : int;
      at_y : int;
      (* Unless they were put there, at the start. *)
      is_moved : bool;
      memory : ground Memory.t;
      status : View.status;
      (* Row by row, [None] where the player sees nothing. *)
      grounds : ground option iarray;
      characters : character list;
      scent_before : View.arc option;
      stairs_before : (int * int) option;
      danger_before : int;
      (* The most seconds that were left since the game started. *)
      longest : int;
      before : before option
    }

  (* The scene that this one follows, on the same floor, and the move since. *)
  and before =
    { old_grounds : ground option iarray;
      old_memory : ground Memory.t;
      dx : int;
      dy : int
    }

  let side = (2 * reach) + 1
  let is_inside ~x ~y = abs x <= reach && abs y <= reach
  let index ~x ~y = ((y + reach) * side) + x + reach

  (* Longer moves are not worth following: the player missed too much. *)
  let is_short ~dx ~dy = abs dx + abs dy <= 3

  (* The server doesn't say who is who. As humans move by one cell at most, and zombies by
     two when they lunge, this finds who could have come from where, so that as many as
     possible do. [old] are the cells where there was someone, and each is given to one
     character at most. *)
  let trace ~(old : (int * int, Game.role) Hashtbl.t) characters =
    let taken_by = Hashtbl.create 16 in
    let origins ({ x; y; role; _ } : character) =
      let was who from = Hashtbl.find_opt old from = Some who in
      (* Nobody is ever cured. *)
      let could_be_there from = was role from || was Game.Human from in
      List.filter
        could_be_there
        [ (x, y); (x, y - 1); (x - 1, y); (x + 1, y); (x, y + 1) ]
      @
      match role with
      | Game.Human -> []
      | Zombie ->
        List.filter (was Zombie) [ (x, y - 2); (x - 2, y); (x + 2, y); (x, y + 2) ]
    in
    (* Takes a cell for the character, if needed by finding another for who has it. *)
    let rec settle tried character =
      List.exists
        (fun from ->
          (not (Hashtbl.mem tried from))
          && (Hashtbl.replace tried from ();
              match Hashtbl.find_opt taken_by from with
              | None -> true
              | Some other -> settle tried other)
          && (Hashtbl.replace taken_by from character;
              true))
        (origins character)
    in
    List.iter
      (fun character -> ignore (settle (Hashtbl.create 16) character : bool))
      characters;
    let origin_of = Hashtbl.create 16 in
    Hashtbl.iter (fun from { x; y; _ } -> Hashtbl.replace origin_of (x, y) from) taken_by;
    List.map
      (fun character ->
        match Hashtbl.find_opt origin_of (character.x, character.y) with
        | None -> character
        | Some (from_x, from_y) -> { character with from_x; from_y })
      characters
  ;;

  (* People are not part of the ground. *)
  let ground_of_tile : View.tile -> ground = function
    | Floor | Human | Zombie | Blind_zombie -> Floor
    | Wall -> Wall
    | Glass -> Glass
    | Stairs_up -> Stairs_up
    | Stairs_down -> Stairs_down
    | Generator { lamps } -> Generator { lamps }
    | Exit_closed -> Exit_closed
    | Exit_open -> Exit_open
    | Daylight -> Daylight
    | Fuse_light -> Fuse_light
    | Flare_light -> Flare_light
    | Shelf -> Shelf
    | Barricade { planks } -> Barricade { planks }
    | Tracks { freshness } -> Tracks { freshness }
  ;;

  let every_ground grounds ~f =
    Iarray.iteri
      (fun i ground ->
        Option.iter (f ~x:((i mod side) - reach) ~y:((i / side) - reach)) ground)
      grounds
  ;;

  (* What is seen replaces what was known. *)
  let remember memory ~floor ~at_x ~at_y grounds =
    let memory = ref memory in
    every_ground grounds ~f:(fun ~x ~y ground ->
      let ground =
        match ground with
        | Tracks _ | Fuse_light | Flare_light -> Floor
        | ground -> ground
      in
      memory := Memory.add (Spot.make ~floor ~x:(at_x + x) ~y:(at_y + y)) ground !memory);
    !memory
  ;;

  let scent t = Option.map snd t.status.scent

  let of_view ?before view =
    let grounds = Array.make (side * side) None
    and people = Array.make (side * side) None in
    View.iter view ~f:(fun ~x ~y tile ->
      if is_inside ~x ~y
      then (
        let i = index ~x ~y in
        match tile with
        | Human -> people.(i) <- Some (Game.Human, false)
        | Zombie -> people.(i) <- Some (Zombie, false)
        | Blind_zombie -> people.(i) <- Some (Zombie, true)
        | tile -> grounds.(i) <- Some (ground_of_tile tile)));
    grounds.(index ~x:0 ~y:0) <- Some (ground_of_tile (View.status view).under);
    let grounds = Iarray.of_array grounds in
    let floor = View.floor view in
    let characters =
      List.concat
        (List.init side (fun row ->
           List.concat
             (List.init side (fun column ->
                let x = column - reach
                and y = row - reach in
                match people.(index ~x ~y) with
                | Some (role, is_blind) ->
                  [ { role; is_blind; x; y; from_x = x; from_y = y } ]
                | None -> []))))
    in
    let characters =
      match (before, View.motion view) with
      | Some before, Moved { dx; dy } when before.floor = floor && is_short ~dx ~dy ->
        let is_player { x; y; _ } = x = 0 && y = 0 in
        let old = Hashtbl.create 16 in
        List.iter
          (fun ({ x; y; role; _ } as character) ->
            if not (is_player character) then Hashtbl.replace old (x - dx, y - dy) role)
          before.characters;
        let player, others = List.partition is_player characters in
        List.map (fun player -> { player with from_x = -dx; from_y = -dy }) player
        @ trace ~old others
      | (Some _ | None), (Moved _ | Elsewhere _) -> characters
    in
    let status = View.status view in
    let #(at_x, at_y, memory) =
      match (before, View.motion view) with
      | Some before, Moved { dx; dy } ->
        #(before.at_x + dx, before.at_y + dy, before.memory)
      | (Some _ | None), Elsewhere { place; _ } ->
        #(place mod View.pattern_width, place / View.pattern_width, Memory.empty)
      | None, Moved _ -> #(0, 0, Memory.empty)
    in
    let longest =
      match before with
      (* Time only goes back when another game starts. *)
      | Some before when before.status.seconds_left >= status.seconds_left -> before.longest
      | Some _ | None -> status.seconds_left
    in
    let memory = remember memory ~floor ~at_x ~at_y grounds in
    let #(is_moved, seed) =
      match (View.motion view, before) with
      | Elsewhere { seed; _ }, _ -> #(false, seed)
      | Moved _, Some { seed; _ } -> #(true, seed)
      | Moved _, None -> #(true, 0)
    in
    let decor =
      match before with
      | Some before when before.seed = seed && before.floor = floor -> before.decor
      | Some _ | None -> Decor.make ~seed ~floor
    in
    let #(scent_before, danger_before) =
      match before with
      | Some before when is_moved -> #(scent before, before.status.danger)
      | Some _ | None -> #(None, 0)
    in
    let stairs_before =
      match (before, View.motion view) with
      | Some before, Moved { dx; dy } when before.floor = floor ->
        Option.map (fun (x, y) -> (x - dx, y - dy)) before.status.stairs
      | (Some _ | None), (Moved _ | Elsewhere _) -> None
    in
    let before =
      match (before, View.motion view) with
      | Some before, Moved { dx; dy } when before.floor = floor && is_short ~dx ~dy ->
        Some { old_grounds = before.grounds; old_memory = before.memory; dx; dy }
      | (Some _ | None), (Moved _ | Elsewhere _) -> None
    in
    { seed; decor; floor; at_x; at_y; is_moved;
      memory; status; grounds; characters; scent_before; stairs_before; danger_before; longest; before }
  ;;

  let is_next ~before t = t.is_moved && before.status.stage = t.status.stage
  ;;

  let decor t = t.decor
  let floor t = t.floor
  let place t ~x ~y = #(t.at_x + x, t.at_y + y)

  let time_gone t =
    if t.longest = 0 then 0. else 1. -. (float t.status.seconds_left /. float t.longest)
  ;;

  let is_alarm_on t = t.status.needed = 0
  let status t = t.status

  let ground t ~x ~y =
    if is_inside ~x ~y then Iarray.get t.grounds (index ~x ~y) else None
  ;;

  let find t memory ~x ~y =
    let spot = Spot.make ~floor:t.floor ~x:(t.at_x + x) ~y:(t.at_y + y) in
    match Memory.find_opt spot memory with
    (* They all open at once. *)
    | Some Exit_closed when t.status.needed = 0 -> Some Exit_open
    | ground -> ground
  ;;

  let remembered t ~x ~y = find t t.memory ~x ~y

  let sight t ~x ~y =
    let is_seen grounds ~x ~y =
      is_inside ~x ~y && Option.is_some (Iarray.get grounds (index ~x ~y))
    in
    let is_seen_now = is_seen t.grounds ~x ~y in
    let was_seen =
      match t.before with
      | Some { old_grounds; dx; dy; _ } -> is_seen old_grounds ~x:(x + dx) ~y:(y + dy)
      | None -> is_seen_now
    in
    match (was_seen, is_seen_now) with
    | true, true -> Seen
    | false, true -> Appears
    | true, false -> Disappears
    | false, false -> Unseen
  ;;

  let remembered_before t ~x ~y =
    Option.bind t.before (fun { old_memory; _ } -> find t old_memory ~x ~y)
  ;;

  let characters t = t.characters
  let scent_before t = t.scent_before
  let stairs_before t = t.stairs_before
  let danger_before t = t.danger_before

  let player t =
    match List.find_opt (fun { x; y; _ } -> x = 0 && y = 0) t.characters with
    | Some player -> player
    (* Every view has its player, but it comes from the network. *)
    | None -> { role = Human; is_blind = false; x = 0; y = 0; from_x = 0; from_y = 0 }
  ;;
end :
sig
  type t

  (** Scenes are made one from the other, from all the views in the order they came. *)
  val of_view : ?before:t -> View.t -> t

  (** Whether this goes on from the scene [before], instead of being the first of a game, or
      of what someone else sees. *)
  val is_next : before:t -> t -> bool

  (** Of this floor, the same during all the game. *)
  val decor : t -> Decor.t

  (** The floor the player is on. *)
  val floor : t -> int

  val status : t -> View.status

  (** Where something is, for lights and stains. As they repeat, it is only right modulo
      [View.pattern_width] and [View.pattern_depth]. But for that, it stays the same while the
      player moves, and is the same for others. *)
  val place : t -> x:int -> y:int -> #(int * int)

  (** How much of the time of the game is over, from 0 to 1. *)
  val time_gone : t -> float

  (** The exits are open. *)
  val is_alarm_on : t -> bool

  (** Positions are relative to the player. [None] where the player sees nothing. It is also
      what is under the characters. *)
  val ground : t -> x:int -> y:int -> ground option

  (** What was there when the player last saw it, now or before, however far it is. *)
  val remembered : t -> x:int -> y:int -> ground option

  (** The same, when the scene before this one was drawn. *)
  val remembered_before : t -> x:int -> y:int -> ground option

  (** Whether the player sees the place, compared to the scene before. *)
  val sight : t -> x:int -> y:int -> sight

  (** Where the player smells someone. *)
  val scent : t -> View.arc option

  (** The same in the scene before. *)
  val scent_before : t -> View.arc option

  (** The staircase to take in the scene before, from where the player is now. *)
  val stairs_before : t -> (int * int) option

  (** How close danger was in the scene before. *)
  val danger_before : t -> int

  (** Everyone the player sees, including the player. *)
  val characters : t -> character list

  val player : t -> character
end)
