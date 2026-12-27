(** Validated game settings.

    A {!Game_t.config} comes straight from the network and can hold anything.
    Holding a [Rules.t] is proof that a level can be generated from it, that
    every player has a cell to start on, and that ticking the game will neither
    spin nor sleep forever. *)

include (struct
  type t = Game_t.config

  (* Making a level keeps the other matches of the domain waiting. *)
  let max_cells = 50_000

  let validate (config : Game_t.config) =
    let ( let* ) = Result.bind in
    let int name value ~min ~max =
      if value >= min && value <= max
      then Ok ()
      else Error (Printf.sprintf "%s must be between %d and %d, not %d" name min max value)
    in
    let float name value ~min ~max =
      (* Written so that nan is refused too. *)
      if value >= min && value <= max
      then Ok ()
      else Error (Printf.sprintf "%s must be between %g and %g, not %g" name min max value)
    in
    (* So that there is always room for a staircase, the exits and a generator. *)
    let* () = int "width" config.width ~min:8 ~max:500 in
    let* () = int "height" config.height ~min:8 ~max:500 in
    let* () = int "number of floors" config.number_of_floor ~min:1 ~max:50 in
    let area = config.width * config.height in
    let* () =
      if area * config.number_of_floor <= max_cells
      then Ok ()
      else Error (Printf.sprintf "the map must not have more than %d cells" max_cells)
    in
    let* () =
      int "max player count" config.max_player_count ~min:1 ~max:(Int.min 1000 (area / 4))
    in
    let* () = int "staircases per floor" config.staircases_per_floor ~min:0 ~max:20 in
    let* () = int "human view radius" config.human_view_radius ~min:0 ~max:200 in
    let* () = int "zombie view radius" config.zombie_view_radius ~min:0 ~max:200 in
    let* () = int "time limit" config.time_limit ~min:1 ~max:86_400 in
    let* () = float "tick delta" config.tick_delta ~min:0.01 ~max:60. in
    let* () = float "window probability" config.window_probability ~min:0. ~max:1. in
    Ok config
  ;;

  let for_players (t : t) count = { t with max_player_count = Int.min count t.max_player_count }
end :
sig
  type t = private Game_t.config

  (** The only way to get a [t]. Explains the first problem found, in words fit for
      the player. *)
  val validate : Game_t.config -> (t, string) result

  (** The same, for a game that not everybody plays. *)
  val for_players : t -> int -> t
end)

let[@zero_alloc] config (t : t) = (t :> Game_t.config)

(** The work a game takes, in updates to send per second. *)
let load t =
  let { Game_t.max_player_count; tick_delta; _ } = config t in
  int_of_float (Float.ceil (float max_player_count /. tick_delta))
;;

(* These were chosen by letting simulated players play thousands of games, with zombies who
   chase, or follow tracks, and others who wait at the exits: when humans hesitate a quarter
   of the time they see a zombie, about a third of them escape. It is a quarter with 8 to 12
   players, and two fifths with 2 or 3. *)

(** How many generators must work for the exits to open. *)
let generators_needed t =
  let count = (config t).max_player_count in
  if count < 4 then 2 else if count < 8 then 3 else 4
;;

(** There are more, or else zombies would only have to guard the last ones. *)
let generators t = generators_needed t + 2

(** How many shelves there are on a floor. A human can make each of them fall once, for it
    to be in the way of zombies until they have broken it. *)
let shelves t =
  let { Game_t.width; height; _ } = config t in
  Int.max 1 (width * height / 35)
;;

(** Enough for zombies not to be able to guard them all. *)
let exits = 4

(** How far the light of the day comes in by an open exit, in steps. Zombies can't stand it,
    or else they would only have to wait in front of the exits. *)
let daylight = 2

(** How many ticks something that takes so many [seconds] lasts. *)
let ticks t ~seconds =
  Int.max 1 (Float.to_int (Float.ceil (seconds /. (config t).tick_delta)))
;;

(** How long humans can stay in it in all, before they count as out: nobody should have to
    wait for those who are safe already. *)
let max_ticks_in_light t = ticks t ~seconds:5.

(** For how long zombies can follow the tracks of a human. *)
let max_age_of_tracks t = ticks t ~seconds:3.

(** For how long those who took a staircase can't take one back. It is next to where they
    arrive: going on in the same direction would often do so. *)
let rest_after_stairs t = ticks t ~seconds:1.

(** For how long zombies can't lunge again, nor those who have just been infected. *)
let rest_after_lunge t = ticks t ~seconds:5.

(** How far zombies hear someone repair a generator on their floor, in cells. *)
let hearing = 7

(** After how long with nobody as close as they can see, and no noise, a zombie is lost and
    smells the nearest human. It comes back as often. *)
let scent_after t = ticks t ~seconds:15.

(** For how long they smell it. *)
let scent_lasts t = ticks t ~seconds:2.

(** The work to repair a generator, in ticks for one human. *)
let repair_work t = ticks t ~seconds:8.

(** For how long a human can answer a {!Needle}. *)
let needle_lasts t = ticks t ~seconds:(Needle.sweep +. Needle.grace)

(** How long they repair in peace before the first and between two of them: this, and up to as
    much again. *)
let rest_between_needles t = ticks t ~seconds:1.5

(** What they win when they stop it where they should, and lose when they don't: the work that
    someone does in this many ticks. *)
let needle_work t = ticks t ~seconds:1.

(** For how long zombies hear it everywhere when they don't. *)
let racket t = ticks t ~seconds:2.

(** The work to break a barricade, in ticks for one zombie. *)
let barricade_work t = ticks t ~seconds:4.

(** When the player asks for nothing else. *)
let default_config : Game_t.config =
  { human_view_radius = 10;
    zombie_view_radius = 8;
    width = 20;
    height = 20;
    max_player_count = 2;
    time_limit = 180;
    tick_delta = 0.5;
    theme_name = `Default;
    map = `Mixed;
    staircases_per_floor = 2;
    number_of_floor = 3;
    window_probability = 0.3
  }
;;
