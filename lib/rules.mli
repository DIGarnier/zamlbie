(** Validated game settings.

    A {!Game_t.config} comes straight from the network and can hold anything.
    Holding a [Rules.t] is proof that a level can be generated from it, that
    every player has a cell to start on, and that ticking the game will neither
    spin nor sleep forever. *)

type t = private Game_t.config

(** Explains the first problem found, in words fit for the player. *)
val validate : Game_t.config -> (t, string) result

val config : t -> Game_t.config
