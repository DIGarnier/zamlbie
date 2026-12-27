(** Now and then, someone who repairs a generator must stop a needle while it is in the zone
    that is lit.

    The server says when, and where the zone is. The client moves the needle, and only answers
    where it was stopped: how long messages take then makes no difference, and the server
    still decides what comes out of it. *)

(** In seconds, from one end to the other. *)
let sweep = 1.4

(** How long an answer can take to come, once it is over. *)
let grace = 0.6

include (struct
  type place = int
  type zone = int

  (* A place is a byte that can also be sent as text. *)
  let places = 100
  let size = 20

  (* Nobody could be ready for an early one, nor should it end too late to see it. *)
  let first_zone = 35
  let last_zone = 75
  let zones = last_zone - first_zone + 1

  let place_of_int i = if i >= 0 && i < places then Some i else None
  let int_of_place place = place
  let zone_of_int i = if i >= 0 && i < zones then Some i else None
  let[@inline] int_of_zone zone = zone

  let place ~after =
    Int.max 0 (Int.min (places - 1) (Float.to_int (after /. sweep *. float places)))
  ;;

  let[@inline] pick chance = Int.min (zones - 1) (Float.to_int (chance *. float zones))

  let is_in zone place =
    let start = first_zone + zone in
    place >= start && place < start + size
  ;;

  let share place = (float place +. 0.5) /. float places

  let ends zone =
    let share i = float (first_zone + i) /. float places in
    (share zone, share (zone + size))
  ;;
end :
sig
  (** Where a needle is. *)
  type place : immediate

  (** Where it should be stopped. *)
  type zone : immediate

  (** So many seconds after it started. *)
  val place : after:float -> place

  (** Given a number from 0 to 1. *)
  val pick : float -> zone

  val is_in : zone -> place -> bool

  (** From 0 to 1, on its way. *)
  val share : place -> float

  (** The same, for where a zone starts and ends. *)
  val ends : zone -> float * float

  (** From 0 to 99. *)
  val int_of_place : place -> int

  val place_of_int : int -> place option

  (** From 0. It fits in a byte, with some to spare. *)
  val int_of_zone : zone -> int
  [@@zero_alloc]

  val zone_of_int : int -> zone option
end)

(** The needle that a client shows. *)
module Dial : sig
  type t

  type outcome =
    | Moving
    | Hit
    | Missed

  (** Nothing to show. *)
  val none : t

  (** When a view comes, with the zone in it. *)
  val next : t -> zone option -> now:float -> t

  (** The player wants it to stop: this is what to answer, unless it no longer moves. *)
  val stop : t -> now:float -> (t * place) option

  (** The zone, how far the needle is from 0 to 1, and what the player should see of it, which
      lasts for a moment once it is over. *)
  val look : t -> now:float -> (zone * float * outcome) option
end = struct
  type dial =
    { zone : zone;
      since : float;
      (* With when it was. *)
      stopped : (place * float) option
    }

  type t = dial option

  type outcome =
    | Moving
    | Hit
    | Missed

  let none = None

  (* How long what came out of it stays. *)
  let lasts = 0.6

  let end_of { since; stopped; _ } =
    match stopped with
    | Some (_, at) -> at
    | None -> since +. sweep
  ;;

  let is_over dial ~now = now >= end_of dial +. lasts

  let next t zone ~now =
    match (t, zone) with
    (* The server hasn't heard of the answer yet, or didn't at all. *)
    | Some dial, Some zone when dial.zone = zone && now < dial.since +. sweep +. grace +. lasts
      -> t
    | _, Some zone -> Some { zone; since = now; stopped = None }
    | Some dial, None ->
      (* They went away from the generator, unless it is over. *)
      if now < end_of dial || is_over dial ~now then None else t
    | None, None -> None
  ;;

  let stop t ~now =
    match t with
    | Some ({ stopped = None; since; _ } as dial) when now < since +. sweep ->
      let place = place ~after:(now -. since) in
      Some (Some { dial with stopped = Some (place, now) }, place)
    | Some _ | None -> None
  ;;

  let look t ~now =
    match t with
    | Some dial when not (is_over dial ~now) ->
      (match dial.stopped with
       | Some (place, _) ->
         Some (dial.zone, share place, if is_in dial.zone place then Hit else Missed)
       | None ->
         let far = Float.max 0. ((now -. dial.since) /. sweep) in
         Some (dial.zone, Float.min 1. far, if far < 1. then Moving else Missed))
    | Some _ | None -> None
  ;;
end
