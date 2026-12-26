(** A one-value mailbox between fibers of the same domain, in which a newer value
    replaces one that was not taken yet. Putting never blocks, so a reader that is stuck
    can't hold up the writer, and always finds the most recent value when it is back. *)

include (struct
  type 'a t =
    { mutable slot : 'a or_null;
      filled : Eio.Condition.t
    }

  let create () = { slot = Null; filled = Eio.Condition.create () }

  let[@zero_alloc] is_empty t =
    match t.slot with
    | Null -> true
    | This _ -> false
  ;;

  let put t value =
    t.slot <- This value;
    Eio.Condition.broadcast t.filled
  ;;

  let rec wait t =
    if is_empty t
    then (
      Eio.Condition.await_no_mutex t.filled;
      wait t)
  ;;

  let rec await t =
    match t.slot with
    | This value ->
      t.slot <- Null;
      value
    | Null ->
      Eio.Condition.await_no_mutex t.filled;
      await t
  ;;
end :
sig
  type 'a t

  val create : unit -> 'a t
  val is_empty : 'a t -> bool [@@zero_alloc]
  val put : 'a t -> 'a -> unit

  (** Until there is a value, and leaves it there. *)
  val wait : 'a t -> unit

  (** Waits for a value. For one reader at a time. *)
  val await : 'a t -> 'a
end)
