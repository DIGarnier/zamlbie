(** What there is to draw around the player, whatever it is made from and however it is
    drawn. For now it is exactly what the server just sent. *)

type ground =
  | Floor
  | Wall
  | Glass
  | Stairs_up
  | Stairs_down

(** How far from the player there can be something. *)
let reach = View.max_offset

include (struct
  type t =
    { floor : int;
      (* Row by row, [None] where the player sees nothing. *)
      tiles : View.tile option iarray
    }

  let side = (2 * reach) + 1
  let is_inside ~x ~y = abs x <= reach && abs y <= reach
  let index ~x ~y = ((y + reach) * side) + x + reach

  let of_view view =
    let tiles = Array.make (side * side) None in
    View.iter view ~f:(fun ~x ~y tile ->
      if is_inside ~x ~y then tiles.(index ~x ~y) <- Some tile);
    { floor = View.floor view; tiles = Iarray.of_array tiles }
  ;;

  let floor t = t.floor
  let tile t ~x ~y = if is_inside ~x ~y then Iarray.get t.tiles (index ~x ~y) else None

  let ground t ~x ~y =
    match tile t ~x ~y with
    | None -> None
    | Some (Floor | Human | Zombie) -> Some Floor
    | Some Wall -> Some Wall
    | Some Glass -> Some Glass
    | Some Stairs_up -> Some Stairs_up
    | Some Stairs_down -> Some Stairs_down
  ;;

  let character t ~x ~y : Game.role option =
    match tile t ~x ~y with
    | Some Human -> Some Human
    | Some Zombie -> Some Zombie
    | Some (Floor | Wall | Glass | Stairs_up | Stairs_down) | None -> None
  ;;
end :
sig
  type t : immutable_data

  val of_view : View.t -> t

  (** The floor the player is on. *)
  val floor : t -> int

  (** Positions are relative to the player. [None] where the player sees nothing. A
      character stands on [Floor]: the server doesn't say what is under them. *)
  val ground : t -> x:int -> y:int -> ground option

  val character : t -> x:int -> y:int -> Game.role option
end)
