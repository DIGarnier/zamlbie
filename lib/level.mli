(** The immutable map of a game: one tile per cell, on every floor. *)

type tile =
  | Empty
  | Wall
  | Glass
  | Stairs_up
  | Stairs_down

type pos =
  { x : int;
    y : int;
    z : int
  }

type t

val width : t -> int
val height : t -> int
val floors : t -> int

(** [index t ~x ~y ~z] identifies a cell of the map; {!get} reads it. *)
val index : t -> x:int -> y:int -> z:int -> int [@@zero_alloc]

val get : t -> int -> tile [@@zero_alloc]
val tile : t -> pos -> tile

(** Neither walls nor windows can be walked through. *)
val walkable : tile -> bool

(** Where a player who ends a tick on this cell is taken. Staircases lead to a
    plain empty cell, so nobody lands in a wall or is carried on again. *)
val follow_stairs : t -> pos -> pos

(** A map without any wall or staircase, shown while waiting for players. *)
val empty : Rules.t -> t

(** Always terminates, and leaves at least [max_player_count] empty cells on
    the ground floor; if the map is too crowded it gets fewer walls and
    staircases than asked for. *)
val generate : rng:Random.State.t -> Rules.t -> t

(** [spawns ~rng t n] are [n] distinct empty cells of the ground floor, or as
    many as there are. *)
val spawns : rng:Random.State.t -> t -> int -> pos list
