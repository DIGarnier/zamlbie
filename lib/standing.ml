(** What players are told between two games: how the last one ended for them, and what the
    next one is waiting for. *)

type t =
  { result : Game.result;
    round : int;  (** The games played so far, this one included. *)
    points : int;  (** Of this player, in all of them. *)
    best : int;  (** The most points that anyone has. *)
    here : int;  (** How many players are still there. *)
    ready : int;  (** How many of them want to play again. *)
    is_ready : bool;  (** Whether this one does. *)
    starts_in : int option  (** Seconds until the others stop waiting for the last ones. *)
  }
