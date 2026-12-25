(** The states a match goes through, and every transition between them:

    {v
      Lobby --(last seat taken)--> Running --(a side wins)-------> Over (Won _)
        |                             \-----(everyone has left)--> Over Abandoned
        \--(nobody came)-----------------------------------------> Over Abandoned
    v}

    Transitions are pure and total. Whatever arrives in whatever state, such as a
    player leaving twice or joining too late, has a defined result. *)

type outcome =
  | Won of Game.role
  | Abandoned

type phase =
  | Lobby of int list  (** The players waiting; always fewer than there are seats. *)
  | Running of Game.t  (** Always has at least one player. *)
  | Over of outcome

type refusal =
  | Already_started
  | Finished

type t

val create : Rules.t -> t
val phase : t -> phase

(** Seats a player, and starts the game if they take the last seat. *)
val join : rng:Random.State.t -> t -> int -> (t, refusal) result

val leave : t -> int -> t

(** Gives up on a lobby nobody is in; changes nothing in any other state. *)
val expire : t -> t

(** Plays one tick of a running game, [elapsed] seconds after it started. *)
val tick : t -> moves:(int -> Game_t.move option) -> elapsed:float -> t
