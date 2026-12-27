(** What it takes to repair a generator, as chosen when the game is created: breakers all
    around it, or panels on two of its sides. *)

type kind = Game_t.repair

(** All of them, by the names that players choose from. *)
let kinds : (kind * string) list =
  [ (`Breakers, "Breakers"); (`Wires, "Wiring panels"); (`Fuses, "Fuse panels") ]
;;

(** In a single word. *)
let word (kind : kind) =
  match kind with
  | `Breakers -> "breakers"
  | `Wires -> "wires"
  | `Fuses -> "fuses"
;;

(** For those who have never done it. *)
let explain (kind : kind) ~has_fingers =
  match kind with
  | `Breakers ->
    (if has_fingers then "FLIP" else "SPACE")
    ^ " flips the breaker on your side, and those around the corners. Light all the lamps. A \
       wrong one makes a noise that every zombie hears."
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
  | Breaker  (** Flip the one on their side. *)
  | Panel of Panel.t  (** Solve the one on their side. *)

include (struct
  type t =
    { lamps : Sides.t;
      (* None if there are breakers. *)
      panels : (Sides.side * Panel.t) list option
    }

  let make (kind : kind) rng sides =
    match kind with
    | `Breakers -> { lamps = Sides.scramble rng sides; panels = None }
    | #Panel.kind as kind ->
      (* On opposite sides if it can be: someone alone has to walk around. *)
      let is_pair pair = List.for_all (fun side -> List.mem side sides) pair in
      let sides =
        match List.filter is_pair Sides.[ [ Left; Right ]; [ Up; Down ] ] with
        | [] -> List.filteri (fun i _ -> i < 2) sides
        | pairs -> List.nth pairs (Random.State.int rng (List.length pairs))
      in
      { lamps = List.fold_left (fun lamps side -> Sides.set lamps side Dark) Sides.none sides;
        panels = Some (List.map (fun side -> (side, Panel.make rng kind)) sides)
      }
  ;;

  let[@zero_alloc] lamps t = t.lamps
  let[@zero_alloc] works t = Sides.works t.lamps

  (* Nothing, a breaker, then all panels. *)
  let no_task = 0
  let breaker = 1
  let first_panel = 2

  let encode_task = function
    | No_task -> no_task
    | Breaker -> breaker
    | Panel panel -> first_panel + Panel.to_int panel
  ;;

  let decode_task i =
    if i = no_task
    then Some No_task
    else if i = breaker
    then Some Breaker
    else Option.map (fun panel -> Panel panel) (Panel.of_int (i - first_panel))
  ;;

  let[@zero_alloc] rec on_side (side : Sides.side) = function
    | [] -> no_task
    | (other, panel) :: panels ->
      if other = side then first_panel + Panel.to_int panel else on_side side panels
  ;;

  let[@zero_alloc] encoded_task t side =
    if Sides.works t.lamps
    then no_task
    else (
      match (Sides.get t.lamps side, t.panels) with
      | No_lamp, _ -> no_task
      | (Dark | Lit), None -> breaker
      | Dark, Some panels -> on_side side panels
      (* What is on it no longer changes. *)
      | Lit, Some _ -> no_task)
  ;;

  let task t side = Option.get (decode_task (encoded_task t side))

  let flip t side =
    match task t side with
    | Breaker ->
      let is_right = List.mem side (Sides.solution t.lamps) in
      ({ t with lamps = Sides.flip t.lamps side }, if is_right then `Quiet else `Noise)
    | No_task | Panel _ -> (t, `Quiet)
  ;;

  let put t side panel =
    match (task t side, t.panels) with
    | Panel now, Some panels when Panel.is_same now panel ->
      let panels = (side, panel) :: List.remove_assoc side panels in
      { panels = Some panels;
        lamps = (if Panel.is_solved panel then Sides.set t.lamps side Lit else t.lamps)
      }
    | (No_task | Breaker | Panel _), _ -> t
  ;;
end :
sig
  type t

  (** With the sides that players can go to. *)
  val make : kind -> Random.State.t -> Sides.side list -> t

  val lamps : t -> Sides.t [@@zero_alloc]
  val works : t -> bool [@@zero_alloc]
  val task : t -> Sides.side -> task

  (** The same as a number that fits in 4 bytes. *)
  val encoded_task : t -> Sides.side -> int
  [@@zero_alloc]

  val encode_task : task -> int
  val decode_task : int -> task option

  (** What the space bar does there, and whether it is a mistake that can be heard. *)
  val flip : t -> Sides.side -> t * [ `Quiet | `Noise ]

  (** The panel there is as they say now, unless it can't be. *)
  val put : t -> Sides.side -> Panel.t -> t
end)
