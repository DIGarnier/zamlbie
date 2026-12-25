(** The rules of a running game, with neither I/O nor clocks: a [t] is an
    immutable value and every function here returns a new one. *)

type role = Game_t.character_type

type player =
  { id : int;
    role : role;
    pos : Level.pos
  }

type t

(** Generates a level, puts the players on it and picks the first zombie among
    them. *)
val start : rng:Random.State.t -> Rules.t -> int list -> t

(** A game on a given level, for tests. *)
val make : Rules.t -> Level.t -> player list -> t

val rules : t -> Rules.t
val players : t -> player list
val remove_player : t -> int -> t

(** One tick: every player makes their move, if they have one, then takes the
    staircase they stand on. Finally the zombies infect the humans they share a
    cell with. *)
val step : t -> moves:(int -> Game_t.move option) -> t

(** Who has won, if the game is over [elapsed] seconds after it started. *)
val winner : t -> elapsed:float -> role option

(** What the given player sees, with coordinates relative to them: exactly one
    entity per visible cell. [None] if they are not in the game. *)
val view : t -> Visibility.t -> int -> Game_t.entity list option

(** What players see while waiting for the game to start. *)
val waiting_view : Rules.t -> int -> Game_t.entity list
