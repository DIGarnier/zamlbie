(** A one-value mailbox between domains, in which a newer value replaces one
    that was not taken yet. Putting never blocks, so a reader that is stuck can't
    hold up the writer, and always finds the most recent value when it is back.

    The kind of ['a] makes the compiler refuse mutable data and closures over
    it: whatever goes through can't be involved in a data race. *)

type ('a : value mod contended portable) t

val create : unit -> ('a : value mod contended portable) t
val put : ('a : value mod contended portable) t -> 'a -> unit
val take : ('a : value mod contended portable) t -> 'a option

(** Waits for a value. For one reader at a time. *)
val await : ('a : value mod contended portable) t -> 'a
