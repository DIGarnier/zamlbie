(** What it takes to repair a generator, as chosen when the game is created: panels on two of
    its sides, or breakers all around it. *)

type kind = Game_t.repair

(** All of them, by the names that players choose from. *)
let kinds : (kind * string) list =
  [ (`Wires, "Wires"); (`Breakers, "Breakers") ]
;;

(** In a single word. *)
let word (kind : kind) =
  match kind with
  | `Breakers -> "breakers"
  | `Wires -> "wires"
;;

(** For those who have never done it. [is_open] is whether they are at a panel. *)
let explain (kind : kind) ~has_fingers ~is_open =
  match kind with
  | `Breakers ->
    (if has_fingers then "Tap PULL" else "Tap SPACE")
    ^ ", then stay put. It flips your lamp and the ones beside it. Light them all!"
  | #Panel.kind when not is_open ->
    "Two sides have a panel. " ^ if has_fingers then "OPEN this one" else "SPACE opens this one"
  | #Panel.kind as kind ->
    Panel.how kind
    ^ (if has_fingers then "" else " Arrows and SPACE work in it.")
    ^ " Leave it half done, and zombies hear you!"
;;

(** Whether a breaker is being pulled. If so, it is how far it will be by the next tick, from 1
    to 100: that is when it flips. *)
type pull =
  | Idle
  | Mine of int  (** They pull it, maybe with others. *)
  | Theirs of int  (** Only others do. *)

(** What someone has to do where they stand. *)
type task =
  | No_task
  | Breaker of pull  (** Pull the one on their side. *)
  | Panel of Panel.t  (** Solve the one on their side. *)

include (struct
  type t =
    { lamps : Sides.t;
      (* None if there are breakers. *)
      panels : (Sides.side * slot) list option;
      (* The breakers that some pull, and for how many ticks they have. *)
      pulls : (Sides.side * effort) list
    }

  and slot =
    { panel : Panel.t;
      dealt : Panel.t;  (* How it was before anyone touched it. *)
      seed : int  (* For the next one. *)
    }

  and effort =
    { by : int list;
      ticks : int
    }

  let deal rng panel = { panel; dealt = panel; seed = Random.State.bits rng }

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
        panels = Some (List.map (fun side -> (side, deal rng (Panel.make rng kind))) sides);
        pulls = []
      }
  ;;

  let[@zero_alloc] lamps t = t.lamps
  let[@zero_alloc] works t = Sides.works t.lamps

  (* Nothing, a breaker with who pulls it and how far it is, then all panels. *)
  let no_task = 0
  let breaker = 1
  let theirs = breaker + 100
  let first_panel = theirs + 101

  let encode_task = function
    | No_task -> no_task
    | Breaker Idle -> breaker
    | Breaker (Mine percent) -> breaker + percent
    | Breaker (Theirs percent) -> theirs + percent
    | Panel panel -> first_panel + Panel.to_int panel
  ;;

  let decode_task i =
    if i = no_task
    then Some No_task
    else if i = breaker
    then Some (Breaker Idle)
    else if i > breaker && i <= theirs
    then Some (Breaker (Mine (i - breaker)))
    else if i > theirs && i < first_panel
    then Some (Breaker (Theirs (i - theirs)))
    else Option.map (fun panel -> Panel panel) (Panel.of_int (i - first_panel))
  ;;

  let[@zero_alloc] rec on_side (side : Sides.side) = function
    | [] -> no_task
    | (other, { panel; _ }) :: panels ->
      if other = side then first_panel + Panel.to_int panel else on_side side panels
  ;;

  let[@zero_alloc] rec is_among id = function
    | [] -> false
    | other :: others -> Int.equal other id || is_among id others
  ;;

  let[@zero_alloc] rec encoded_pull (side : Sides.side) ~id ~heavy = function
    | [] -> breaker
    | (other, { by; ticks }) :: pulls ->
      if other = side
      then (if is_among id by then breaker else theirs) + Int.min 100 ((ticks + 1) * 100 / heavy)
      else encoded_pull side ~id ~heavy pulls
  ;;

  let[@zero_alloc] encoded_task t side ~id ~heavy =
    if Sides.works t.lamps
    then no_task
    else (
      match (Sides.get t.lamps side, t.panels) with
      | No_lamp, _ -> no_task
      | (Dark | Lit), None -> encoded_pull side ~id ~heavy t.pulls
      | Dark, Some panels -> on_side side panels
      (* What is on it no longer changes. *)
      | Lit, Some _ -> no_task)
  ;;

  let has_breakers t = Option.is_none t.panels
  let is_pulled t = t.pulls <> []

  let has_breaker t side =
    has_breakers t && Sides.get t.lamps side <> No_lamp && not (works t)
  ;;

  let start t side ~id =
    if has_breaker t side
    then (
      let { by; ticks } =
        Option.value (List.assoc_opt side t.pulls) ~default:{ by = []; ticks = 0 }
      in
      let by = if is_among id by then by else id :: by in
      { t with pulls = (side, { by; ticks }) :: List.remove_assoc side t.pulls })
    else t
  ;;

  let pull t side ~is_there ~heavy =
    match List.assoc_opt side t.pulls with
    | None -> (t, `Quiet)
    | Some { by; ticks } ->
      let pulls = List.remove_assoc side t.pulls in
      let by = List.filter is_there by in
      if by = []
      then ({ t with pulls }, `Quiet)
      else if ticks + 1 < heavy
      then ({ t with pulls = (side, { by; ticks = ticks + 1 }) :: pulls }, `Quiet)
      else (
        let is_right = List.mem side (Sides.solution t.lamps) in
        let lamps = Sides.flip t.lamps side in
        (* Nothing can stop it once it works. *)
        let pulls = if Sides.works lamps then [] else pulls in
        ({ t with lamps; pulls }, if is_right then `Quiet else `Noise))
  ;;

  let put t side panel =
    match (Sides.get t.lamps side, t.panels) with
    | Dark, Some panels when Panel.is_same (List.assoc side panels).panel panel ->
      let slot = { (List.assoc side panels) with panel } in
      { t with
        panels = Some ((side, slot) :: List.remove_assoc side panels);
        lamps = (if Panel.is_solved panel then Sides.set t.lamps side Lit else t.lamps)
      }
    | (No_lamp | Dark | Lit), _ -> t
  ;;

  let leave t side =
    match (Sides.get t.lamps side, t.panels) with
    | Dark, Some panels when not (works t) ->
      let { panel; dealt; seed } = List.assoc side panels in
      if Panel.to_int panel = Panel.to_int dealt
      then (t, `Quiet)
      else (
        let rng = Random.State.make [| seed |] in
        let slot = deal rng (Panel.another rng panel) in
        ({ t with panels = Some ((side, slot) :: List.remove_assoc side panels) }, `Noise))
    | (No_lamp | Dark | Lit), _ -> (t, `Quiet)
  ;;
end :
sig
  type t

  (** With the sides that players can go to. Below, breakers are [heavy]: it is for how many
      ticks they must be pulled. *)
  val make : kind -> Random.State.t -> Sides.side list -> t

  val lamps : t -> Sides.t [@@zero_alloc]
  val works : t -> bool [@@zero_alloc]

  (** The [task] of a player there, as a number that fits in 4 bytes. *)
  val encoded_task : t -> Sides.side -> id:int -> heavy:int -> int
  [@@zero_alloc]

  val encode_task : task -> int
  val decode_task : int -> task option

  (** Rather than panels. *)
  val has_breakers : t -> bool

  (** Whether someone is pulling any of them. *)
  val is_pulled : t -> bool

  (** Whether there is a breaker, that can be pulled. *)
  val has_breaker : t -> Sides.side -> bool

  (** A player starts to pull it, or helps who does, which isn't faster. *)
  val start : t -> Sides.side -> id:int -> t

  (** A tick goes by. As long as one of those who pull a breaker [is_there], it goes on, and
      flips in the end. If they have all left, it springs back. With whether that is a
      mistake that can be heard. *)
  val pull : t -> Sides.side -> is_there:(int -> bool) -> heavy:int -> t * [ `Quiet | `Noise ]

  (** The panel there is as they say now, unless it can't be. *)
  val put : t -> Sides.side -> Panel.t -> t

  (** Nobody is there. If its panel was left half done, another one takes its place, and that
      can be heard. What was undone was never started. *)
  val leave : t -> Sides.side -> t * [ `Quiet | `Noise ]
end)
