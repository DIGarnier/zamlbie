(** How often views come, to know for how long people should walk: until the next one, even
    if it is late. The less regular they are, the longer it takes, but no more than needed:
    what is on the screen is late by as much. *)

include (struct
  type t =
    { mutable last : float;
      (* How long there usually is between two views. *)
      mutable tick : float;
      (* By how much they have been late, lately. *)
      mutable late : float
    }

  let create ~tick = { last = neg_infinity; tick; late = 0.05 *. tick }

  let next_view t ~now =
    let gap = now -. t.last in
    t.last <- now;
    (* After a cut, all those that were stuck come at once: they tell nothing. *)
    if gap > 0.4 *. t.tick && gap < 2. *. t.tick
    then (
      t.late <- Float.max (gap -. t.tick) (0.985 *. t.late);
      t.tick <- t.tick +. (0.1 *. (gap -. t.tick)));
    Float.min (1.6 *. t.tick) ((1.04 *. t.tick) +. (1.2 *. t.late))
  ;;
end :
sig
  type t

  (** [tick] is how many seconds there should be. *)
  val create : tick:float -> t

  (** To call when a view comes. For how many seconds people should walk. *)
  val next_view : t -> now:float -> float
end)
