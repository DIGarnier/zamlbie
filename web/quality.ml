(** Draws fewer pixels on what is too slow for all of them: it is better to see less sharp
    pictures than to see them move by jumps. *)

include (struct
  type t =
    { mutable last : float;
      mutable scale : float;
      (* The shortest there is between two frames, which is what the screen can do. *)
      mutable best : float;
      mutable frames : int;
      mutable late : int
    }

  let create () = { last = 0.; scale = 1.; best = 1. /. 30.; frames = 0; late = 0 }
  let scale t = t.scale

  (* Frames to look at before deciding. *)
  let enough = 90

  let measure t ~now =
    let gap = now -. t.last in
    t.last <- now;
    (* Nothing is drawn when the page is hidden. *)
    if gap <= 0. || gap > 0.5
    then false
    else (
      (* Not the shortest one, as they are not measured well. *)
      t.best <- Float.max 0.004 (Float.min t.best ((0.8 *. t.best) +. (0.2 *. gap)));
      t.frames <- t.frames + 1;
      if gap > 1.6 *. t.best then t.late <- t.late + 1;
      if t.frames < enough
      then false
      else (
        let is_slow = 4 * t.late > t.frames in
        t.frames <- 0;
        t.late <- 0;
        if is_slow && t.scale > 0.4
        then (
          t.scale <- 0.8 *. t.scale;
          true)
        else false))
  ;;
end :
sig
  type t

  val create : unit -> t

  (** By how much to multiply the size of the picture. *)
  val scale : t -> float

  (** To call for each frame. Returns whether the scale has just changed. *)
  val measure : t -> now:float -> bool
end)
