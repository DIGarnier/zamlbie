(** What it takes to repair a generator, as chosen when the game is created: breakers all
    around it, or panels on two of its sides. *)

type kind = Game_t.repair

(** All of them, by the names that players choose from. *)
let kinds : (kind * string) list =
  [ (`Breakers, "Breakers"); (`Wires, "Wiring panels") ]
;;

(** In a single word. *)
let word (kind : kind) =
  match kind with
  | `Breakers -> "breakers"
  | `Wires -> "wires"
;;

(** For those who have never done it. *)
let explain (kind : kind) ~has_fingers =
  match kind with
  | `Breakers ->
    (if has_fingers then "The button" else "SPACE")
    ^ " pulls the breaker on your side. It is heavy: stay for 2 seconds. Your lamp changes, and \
       those around the corners. Light them all. Zombies on your floor hear you pull, and \
       all of them hear a wrong one."
  | #Panel.kind as kind ->
    (if has_fingers
     then "OPEN the panel and tap in it. "
     else "SPACE opens the panel, then arrows and SPACE work in it. Hold SPACE to get out. ")
    ^ Panel.how kind
    ^ " There is another panel on the other side."
;;

(** What someone has to do where they stand. *)
type task =
  | No_task
  | Breaker of { pulled : int }
      (** Pull the one on their side. It is 0 if nobody does, or else how far it will be by
          the next tick, up to 100: that is when it flips. *)
  | Panel of Panel.t  (** Solve the one on their side. *)

include (struct
  type t =
    { lamps : Sides.t;
      (* None if there are breakers. *)
      panels : (Sides.side * Panel.t) list option;
      (* The breakers that someone pulls, and for how many ticks they have. *)
      pulls : (Sides.side * int) list
    }

  let make (kind : kind) rng sides =
    match kind with
    | `Breakers -> { lamps = Sides.scramble rng sides; panels = None; pulls = [] }
    | #Panel.kind as kind ->
      (* On opposite sides if it can be: someone alone has to walk around. *)
      let is_pair pair = List.for_all (fun side -> List.mem side sides) pair in
      let sides =
        match List.filter is_pair Sides.[ [ Left; Right ]; [ Up; Down ] ] with
        | [] -> List.filteri (fun i _ -> i < 2) sides
        | pairs -> List.nth pairs (Random.State.int rng (List.length pairs))
      in
      { lamps = List.fold_left (fun lamps side -> Sides.set lamps side Dark) Sides.none sides;
        panels = Some (List.map (fun side -> (side, Panel.make rng kind)) sides);
        pulls = []
      }
  ;;

  let[@zero_alloc] lamps t = t.lamps
  let[@zero_alloc] works t = Sides.works t.lamps

  (* Nothing, a breaker with how far it is, then all panels. *)
  let no_task = 0
  let breaker = 1
  let first_panel = breaker + 101

  let encode_task = function
    | No_task -> no_task
    | Breaker { pulled } -> breaker + pulled
    | Panel panel -> first_panel + Panel.to_int panel
  ;;

  let decode_task i =
    if i = no_task
    then Some No_task
    else if i >= breaker && i < first_panel
    then Some (Breaker { pulled = i - breaker })
    else Option.map (fun panel -> Panel panel) (Panel.of_int (i - first_panel))
  ;;

  let[@zero_alloc] rec on_side (side : Sides.side) = function
    | [] -> no_task
    | (other, panel) :: panels ->
      if other = side then first_panel + Panel.to_int panel else on_side side panels
  ;;

  let[@zero_alloc] rec pulled_for (side : Sides.side) = function
    | [] -> 0
    | (other, ticks) :: pulls -> if other = side then ticks else pulled_for side pulls
  ;;

  let[@zero_alloc] encoded_task t side ~heavy =
    if Sides.works t.lamps
    then no_task
    else (
      match (Sides.get t.lamps side, t.panels) with
      | No_lamp, _ -> no_task
      | (Dark | Lit), None ->
        (match pulled_for side t.pulls with
         | 0 -> breaker
         | ticks -> breaker + Int.min 100 ((ticks + 1) * 100 / heavy))
      | Dark, Some panels -> on_side side panels
      (* What is on it no longer changes. *)
      | Lit, Some _ -> no_task)
  ;;

  let task t side ~heavy = Option.get (decode_task (encoded_task t side ~heavy))

  let has_breakers t = Option.is_none t.panels
  let is_pulled t = t.pulls <> []

  let has_breaker t side =
    has_breakers t && Sides.get t.lamps side <> No_lamp && not (works t)
  ;;

  let start t side =
    if has_breaker t side && not (List.mem_assoc side t.pulls)
    then { t with pulls = (side, 0) :: t.pulls }
    else t
  ;;

  let pull t side ~is_there ~heavy =
    match List.assoc_opt side t.pulls with
    | None -> (t, `Quiet)
    | Some ticks ->
      let pulls = List.remove_assoc side t.pulls in
      if not is_there
      then ({ t with pulls }, `Quiet)
      else if ticks + 1 < heavy
      then ({ t with pulls = (side, ticks + 1) :: pulls }, `Quiet)
      else (
        let is_right = List.mem side (Sides.solution t.lamps) in
        let lamps = Sides.flip t.lamps side in
        (* Nothing can stop it once it works. *)
        let pulls = if Sides.works lamps then [] else pulls in
        ({ t with lamps; pulls }, if is_right then `Quiet else `Noise))
  ;;

  let put t side panel =
    match (Sides.get t.lamps side, t.panels) with
    | Dark, Some panels when Panel.is_same (List.assoc side panels) panel ->
      let panels = (side, panel) :: List.remove_assoc side panels in
      { t with
        panels = Some panels;
        lamps = (if Panel.is_solved panel then Sides.set t.lamps side Lit else t.lamps)
      }
    | (No_lamp | Dark | Lit), _ -> t
  ;;
end :
sig
  type t

  (** With the sides that players can go to. Below, breakers are [heavy]: it is for how many
      ticks they must be pulled. *)
  val make : kind -> Random.State.t -> Sides.side list -> t

  val lamps : t -> Sides.t [@@zero_alloc]
  val works : t -> bool [@@zero_alloc]
  val task : t -> Sides.side -> heavy:int -> task

  (** The same as a number that fits in 4 bytes. *)
  val encoded_task : t -> Sides.side -> heavy:int -> int
  [@@zero_alloc]

  val encode_task : task -> int
  val decode_task : int -> task option

  (** Rather than panels. *)
  val has_breakers : t -> bool

  (** Whether someone is pulling any of them. *)
  val is_pulled : t -> bool

  (** Whether there is a breaker, that can be pulled. *)
  val has_breaker : t -> Sides.side -> bool

  (** Someone starts to pull it, if nobody does. *)
  val start : t -> Sides.side -> t

  (** A tick goes by. If someone [is_there], the breaker that was being pulled goes on, and
      flips in the end. If nobody is, it springs back. With whether that is a mistake that
      can be heard. *)
  val pull : t -> Sides.side -> is_there:bool -> heavy:int -> t * [ `Quiet | `Noise ]

  (** The panel there is as they say now, unless it can't be. *)
  val put : t -> Sides.side -> Panel.t -> t
end)
