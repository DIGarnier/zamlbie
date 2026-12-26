(** What there is to draw around the player, whatever it is made from and however it is
    drawn. For now it is exactly what the server just sent, and how it differs from what
    it sent before. *)

type ground =
  | Floor
  | Wall
  | Glass
  | Stairs_up
  | Stairs_down
  | Generator of { lamps : int }
  | Exit_closed
  | Exit_open
  | Daylight
  | Shelf
  | Barricade of { planks : int }

(** Positions are relative to the player, where they are now. *)
type character =
  { role : Game.role;
    x : int;
    y : int;
    (* Where they were in the scene before. The same as [x] and [y] if they did not move,
       or were not seen. *)
    from_x : int;
    from_y : int
  }

(** How far from the player there can be something. *)
let reach = View.max_offset

include (struct
  type t =
    { floor : int;
      status : View.status;
      (* Row by row, [None] where the player sees nothing. *)
      tiles : View.tile option iarray;
      characters : character list
    }

  let side = (2 * reach) + 1
  let is_inside ~x ~y = abs x <= reach && abs y <= reach
  let index ~x ~y = ((y + reach) * side) + x + reach

  (* Longer moves are not worth following: the player missed too much. *)
  let is_short ~dx ~dy = abs dx + abs dy <= 3

  (* The server doesn't say who is who. As everybody moves by one cell at most, this finds
     who could have come from where, so that as many as possible do. [old] are the cells
     where there was someone, and each is given to one character at most. *)
  let trace ~(old : (int * int, Game.role) Hashtbl.t) characters =
    let taken_by = Hashtbl.create 16 in
    let origins { x; y; role; _ } =
      [ (x, y); (x, y - 1); (x - 1, y); (x + 1, y); (x, y + 1) ]
      |> List.filter (fun from ->
        match Hashtbl.find_opt old from with
        | None -> false
        (* Nobody is ever cured. *)
        | Some Game.Zombie -> role = Zombie
        | Some Human -> true)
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

  let of_view ?before view =
    let tiles = Array.make (side * side) None in
    View.iter view ~f:(fun ~x ~y tile ->
      if is_inside ~x ~y then tiles.(index ~x ~y) <- Some tile);
    let floor = View.floor view in
    let characters =
      List.concat
        (List.init side (fun row ->
           List.concat
             (List.init side (fun column ->
                let x = column - reach
                and y = row - reach in
                let character role = [ { role; x; y; from_x = x; from_y = y } ] in
                match tiles.(index ~x ~y) with
                | Some View.Human -> character Game.Human
                | Some Zombie -> character Zombie
                | Some _ | None -> []))))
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
      | (Some _ | None), (Moved _ | Elsewhere) -> characters
    in
    { floor; status = View.status view; tiles = Iarray.of_array tiles; characters }
  ;;

  let floor t = t.floor
  let status t = t.status

  let ground t ~x ~y =
    match if is_inside ~x ~y then Iarray.get t.tiles (index ~x ~y) else None with
    | None -> None
    | Some (Floor | Human | Zombie) -> Some Floor
    | Some Wall -> Some Wall
    | Some Glass -> Some Glass
    | Some Stairs_up -> Some Stairs_up
    | Some Stairs_down -> Some Stairs_down
    | Some (Generator { lamps }) -> Some (Generator { lamps })
    | Some Exit_closed -> Some Exit_closed
    | Some Exit_open -> Some Exit_open
    | Some Daylight -> Some Daylight
    | Some Shelf -> Some Shelf
    | Some (Barricade { planks }) -> Some (Barricade { planks })
  ;;

  let characters t = t.characters

  let player t =
    match List.find_opt (fun { x; y; _ } -> x = 0 && y = 0) t.characters with
    | Some player -> player
    (* Every view has its player, but it comes from the network. *)
    | None -> { role = Human; x = 0; y = 0; from_x = 0; from_y = 0 }
  ;;
end :
sig
  type t : immutable_data

  (** Scenes are made one from the other, from all the views in the order they came. *)
  val of_view : ?before:t -> View.t -> t

  (** The floor the player is on. *)
  val floor : t -> int

  val status : t -> View.status

  (** Positions are relative to the player. [None] where the player sees nothing. A
      character stands on [Floor]: the server doesn't say what is under them. *)
  val ground : t -> x:int -> y:int -> ground option

  (** Everyone the player sees, including the player. *)
  val characters : t -> character list

  val player : t -> character
end)
