type ('a : value mod contended portable) t =
  { slot : 'a option Atomic.t;
    filled : Eio.Condition.t
  }

let create () = { slot = Atomic.make None; filled = Eio.Condition.create () }
let take t = Atomic.exchange t.slot None

let put t value =
  Atomic.set t.slot (Some value);
  Eio.Condition.broadcast t.filled
;;

let await t = Eio.Condition.loop_no_mutex t.filled (fun () -> take t)
