(** How domains talk to each other: whatever one sends is received by another, once and in
    order.

    The kind of ['a] makes the compiler refuse mutable data and closures over it, so
    nothing that goes through can be involved in a data race. And what is sent is given
    away: the sender can't use it any more, which is how the front hands over sockets. *)

include (struct
  type ('a : value mod contended portable) t = 'a Eio.Stream.t

  (* Never full, so that the front doesn't wait for a worker, nor a match for the front. *)
  let create () = Eio.Stream.create max_int
  let send = Eio.Stream.add

  (* The sender gave it away, and the queue has just forgotten it. *)
  let receive t = Obj.magic_unique (Eio.Stream.take t)

  let discard t ~f =
    let rec go () =
      match Obj.magic_unique (Eio.Stream.take_nonblocking t) with
      | None -> ()
      | Some message ->
        f message;
        go ()
    in
    go ()
  ;;
end :
sig
  type ('a : value mod contended portable) t

  val create : unit -> ('a : value mod contended portable) t

  (** Never waits. *)
  val send : ('a : value mod contended portable) t -> 'a @ unique -> unit

  (** Waits for a message. *)
  val receive : ('a : value mod contended portable) t -> 'a @ unique

  (** Empties the mailbox, passing every message to [f]. *)
  val discard : ('a : value mod contended portable) t -> f:('a @ unique -> unit) -> unit
end)
