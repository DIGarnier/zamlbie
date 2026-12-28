(** What players are told between two games: how the last one ended for them, and what the
    next one is waiting for. *)

type t =
  { result : Game.result;
    round : int;  (** The games played so far, this one included. *)
    points : int;  (** Of this player, in all of them. *)
    best : int;  (** The most points that anyone has. *)
    next : Waiting.t
  }
