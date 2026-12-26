(** Where people are on their way from one cell to the next, for a screen that is drawn many
    times between two views.

    Everyone always goes on from where they are on the screen, even if a view comes too
    early, and takes a little longer than there is between two views: who keeps walking never
    stops, nor jumps, even if views come at uneven times. *)

type person =
  { character : Scene.character;
    slot : int;  (** The same for as long as they are seen. *)
    late_x : float;  (** How far behind they were when this started, in cells. *)
    late_y : float;
    is_new : bool  (** They were not seen before. *)
  }

include (struct
  type t =
    { people : person list;
      at_x : int;
      at_y : int;
      start : float;
      duration : float;
      next_slot : int
    }

  (* Further than this is not a walk. *)
  let furthest = 4.

  (* Who has less than a cell to go does it as fast as the others, not in as long. *)
  let[@inline] offset t { late_x; late_y; _ } ~now =
    let far = Float.hypot late_x late_y in
    let duration = t.duration *. Float.min 1. far in
    if now -. t.start >= duration
    then #(0., 0.)
    else (
      let k = Float.min 1. (1. -. ((now -. t.start) /. duration)) in
      #(late_x *. k, late_y *. k))
  ;;

  let next ?before scene ~now ~duration =
    let #(at_x, at_y) = Scene.place scene ~x:0 ~y:0 in
    let next_slot = ref (Option.fold before ~none:0 ~some:(fun t -> t.next_slot)) in
    let start (character : Scene.character) =
      let was =
        Option.bind before (fun t ->
          let x = at_x + character.from_x - t.at_x
          and y = at_y + character.from_y - t.at_y in
          List.find_opt
            (fun { character; _ } -> character.x = x && character.y = y)
            t.people
          |> Option.map (fun person -> (t, person)))
      in
      match was with
      | None ->
        incr next_slot;
        { character; slot = !next_slot; late_x = 0.; late_y = 0.; is_new = true }
      | Some (t, person) ->
        let #(x, y) = offset t person ~now in
        let late_x = x +. float (t.at_x + person.character.x - at_x - character.x)
        and late_y = y +. float (t.at_y + person.character.y - at_y - character.y) in
        let is_walk = Float.hypot late_x late_y <= furthest in
        { character;
          slot = person.slot;
          late_x = (if is_walk then late_x else 0.);
          late_y = (if is_walk then late_y else 0.);
          is_new = false
        }
    in
    let people = List.map start (Scene.characters scene) in
    { people; at_x; at_y; start = now; duration; next_slot = !next_slot }
  ;;

  let people t = t.people

  let player t ~now =
    match
      List.find_opt (fun { character = { x; y; _ }; _ } -> x = 0 && y = 0) t.people
    with
    | Some person -> offset t person ~now
    | None -> #(0., 0.)
  ;;

  let progress t ~now ~over = Float.max 0. (Float.min 1. ((now -. t.start) /. over))
end :
sig
  type t

  (** [before] is for the scene before this one, unless another game started. Times are in
      seconds. *)
  val next : ?before:t -> Scene.t -> now:float -> duration:float -> t

  val people : t -> person list

  (** How far they are from the cell they go to, in cells. *)
  val offset : t -> person -> now:float -> #(float * float)

  (** The same for the player. *)
  val player : t -> now:float -> #(float * float)

  (** From 0 to 1, for what takes [over] seconds from the start. *)
  val progress : t -> now:float -> over:float -> float
end)
