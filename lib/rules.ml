(** Validated game settings.

    A {!Game_t.config} comes straight from the network and can hold anything.
    Holding a [Rules.t] is proof that a level can be generated from it, that
    every player has a cell to start on, and that ticking the game will neither
    spin nor sleep forever. *)

include (struct
  type t = Game_t.config

  (* Making a level keeps the other matches of the domain waiting. *)
  let max_cells = 250_000
  let max_walls = 10_000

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
    let* () = int "width" config.width ~min:1 ~max:500 in
    (* A staircase needs a row above it and one below. *)
    let* () = int "height" config.height ~min:3 ~max:500 in
    let* () = int "number of floors" config.number_of_floor ~min:1 ~max:50 in
    let area = config.width * config.height in
    let* () =
      if area * config.number_of_floor <= max_cells
      then Ok ()
      else Error (Printf.sprintf "the map must not have more than %d cells" max_cells)
    in
    let* () =
      int "max player count" config.max_player_count ~min:1 ~max:(Int.min 1000 area)
    in
    let* () = int "walls per floor" config.walls_per_floor ~min:0 ~max:max_walls in
    let* () =
      if config.walls_per_floor * config.number_of_floor <= max_walls
      then Ok ()
      else Error (Printf.sprintf "the map must not have more than %d walls" max_walls)
    in
    let* () = int "staircases per floor" config.staircases_per_floor ~min:0 ~max:100 in
    let* () = int "human view radius" config.human_view_radius ~min:0 ~max:200 in
    let* () = int "zombie view radius" config.zombie_view_radius ~min:0 ~max:200 in
    let* () = int "time limit" config.time_limit ~min:1 ~max:86_400 in
    let* () = float "tick delta" config.tick_delta ~min:0.01 ~max:60. in
    let* () = float "window probability" config.window_probability ~min:0. ~max:1. in
    Ok config
  ;;
end :
sig
  type t = private Game_t.config

  (** The only way to get a [t]. Explains the first problem found, in words fit for
      the player. *)
  val validate : Game_t.config -> (t, string) result
end)

let[@zero_alloc] config (t : t) = (t :> Game_t.config)

(** The work a game takes, in updates to send per second. *)
let load t =
  let { Game_t.max_player_count; tick_delta; _ } = config t in
  int_of_float (Float.ceil (float max_player_count /. tick_delta))
;;
