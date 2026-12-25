(** A match as an actor: one fiber runs its {!Lifecycle} and owns all of its
    state. The rest of the server, on any domain, only holds a [t], through which
    it sends events, and the {!Seat} of a player. *)

module Seat : sig
  type t

  (** What the match shows a player. *)
  type screen =
    | View of Game_t.game
    | Game_over of Game.role  (** Final. *)
    | Aborted  (** Final: the match ended without a winner. *)

  val id : t -> int

  (** Only the last move made during a tick counts. *)
  val move : t -> Game_t.move -> unit

  (** Waits for something new to show. A player too slow to see every view
      misses the older ones, but never the final screen. *)
  val next_screen : t -> screen
end

type t

type refusal =
  | Not_found
  | Refused of Lifecycle.refusal

val refusal_to_string : refusal -> string

(** Registers a new match, waiting for players. It must then be {!run}. *)
val create : Rules.t -> t

val id : t -> int
val find : int -> t option

(** The matches players can still join. *)
val lobbies : unit -> Game_t.lobby_list

(** Runs the match until it is over; a lobby that stays empty for ten minutes is
    abandoned. Whatever happens, it is then unregistered
    and every player is told. *)
val run : clock:_ Eio.Time.Mono.t -> t -> unit

(** [with_seat id f] joins a match and calls [f] with the seat obtained. The
    seat is given up when [f] returns, raises or is cancelled. *)
val with_seat : int -> (Seat.t -> 'a) -> ('a, refusal) result
