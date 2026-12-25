(** What a player can see: 32 rays are cast around them, each running out of
    energy with distance and stopped by walls. Windows only slow rays down. *)

(** Precomputed rays and working memory for one level. Not thread-safe: each
    match owns its own. *)
type t

val create : Rules.t -> t

(** [scan t level ~from ~radius] finds the cells visible from [from], replacing
    the result of the previous scan. The map's outer edge, one cell around it,
    is visible too. The radius is capped to the largest one in the rules. *)
val scan : t -> Level.t -> from:Level.pos -> radius:int -> unit

(** [claim t ~x ~y] is true if the cell is visible and is being claimed for the
    first time since the last scan. It lets several things standing on one cell
    settle which of them is shown. *)
val claim : t -> x:int -> y:int -> bool

(** Folds over the visible cells nobody claimed, each exactly once. *)
val fold_unclaimed : t -> init:'a -> f:('a -> x:int -> y:int -> 'a) -> 'a
