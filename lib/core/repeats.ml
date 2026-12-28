(** Tells a key that is held from one that is pressed many times, in a terminal: it never says
    when a key is released, but sends one that is held again and again, faster than fingers. *)

include (struct
  type t =
    { last : float;
      (* How many came too fast in a row. *)
      fast : int;
      (* The last presses, of which the first repeat is one: it comes late. *)
      presses : float list
    }

  let none = { last = neg_infinity; fast = 0; presses = [] }

  (* Some terminals only repeat ten times per second. *)
  let too_fast = 0.11

  let press t ~now =
    if now -. t.last >= too_fast
    then (
      let presses = now :: List.filteri (fun i _ -> i < 1) t.presses in
      ({ last = now; fast = 0; presses }, `Pressed))
    else (
      let t = { t with last = now; fast = t.fast + 1 } in
      match t.presses with
      | [ _; since ] when t.fast = 2 -> (t, `Held since)
      | _ -> (t, `Repeated))
  ;;
end :
sig
  type t

  val none : t

  (** When the key comes. It is said to be held once, with when it went down. *)
  val press : t -> now:float -> t * [ `Pressed | `Repeated | `Held of float ]
end)
