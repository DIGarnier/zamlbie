open Cmdliner

type command =
  | Create of Game_t.config
  | Join of int
  | Test of Game_t.config
  | List

type parsed_args =
  { command : command;
    server_url : string option
  }

open struct
  let game_config_term =
    let open Game_t in
    let mk_config
      width
      height
      human_view_radius
      zombie_view_radius
      max_player_count
      time_limit
      tick_delta
      map
      staircases_per_floor
      number_of_floor
      window_probability
      repair
      =
      { width;
        height;
        human_view_radius;
        zombie_view_radius;
        max_player_count;
        time_limit;
        tick_delta;
        theme_name = `Default;
        map;
        staircases_per_floor;
        number_of_floor;
        window_probability;
        repair
      }
    in
    let opt_int ~short ~long default doc =
      Arg.(value & opt int default & info [ short; long ] ~doc)
    in
    let opt_float ~short ~long default doc =
      Arg.(value & opt float default & info [ short; long ] ~doc)
    in
    let width =
      opt_int ~short:"w" ~long:"width" Config.default_game_config.width "Width of the game"
    in
    let height =
      opt_int
        ~short:"h"
        ~long:"height"
        Config.default_game_config.height
        "Height of the game"
    in
    let human_view_radius =
      opt_int
        ~short:"H"
        ~long:"human-view-radius"
        Config.default_game_config.human_view_radius
        "Human view radius"
    in
    let zombie_view_radius =
      opt_int
        ~short:"Z"
        ~long:"zombie-view-radius"
        Config.default_game_config.zombie_view_radius
        "Zombie view radius"
    in
    let max_player_count =
      opt_int
        ~short:"p"
        ~long:"max-player-count"
        Config.default_game_config.max_player_count
        "Max players"
    in
    let time_limit =
      opt_int
        ~short:"t"
        ~long:"time-limit"
        Config.default_game_config.time_limit
        "Time limit in seconds"
    in
    let tick_delta =
      opt_float
        ~short:"d"
        ~long:"tick-delta"
        Config.default_game_config.tick_delta
        "Tick delta time in seconds"
    in
    let style =
      let maps =
        [ ("rooms", `Rooms);
          ("maze", `Maze);
          ("cave", `Cave);
          ("warehouse", `Warehouse);
          ("open", `Open);
          ("mixed", `Mixed)
        ]
      in
      Arg.(
        value
        & opt (enum maps) Config.default_game_config.map
        & info
            [ "m"; "map" ]
            ~doc:("What floors look like: " ^ doc_alts_enum maps ^ ". Mixed has the first four"))
    in
    let staircases_per_floor =
      opt_int
        ~short:"S"
        ~long:"staircases-per-floor"
        Config.default_game_config.staircases_per_floor
        "Staircases per floor"
    in
    let number_of_floor =
      opt_int
        ~short:"n"
        ~long:"number-of-floor"
        Config.default_game_config.number_of_floor
        "Number of floors"
    in
    let window_probability =
      opt_float
        ~short:"g"
        ~long:"window-probability"
        Config.default_game_config.window_probability
        "Probability of windows appearing in walls (0.0-1.0)"
    in
    let repair =
      let ways = List.map (fun (kind, _) -> (Repair.word kind, kind)) Repair.kinds in
      Arg.(
        value
        & opt (enum ways) Config.default_game_config.repair
        & info
            [ "r"; "repair" ]
            ~doc:("What humans do to repair a generator: " ^ doc_alts_enum ways))
    in
    Term.(
      const mk_config
      $ width
      $ height
      $ human_view_radius
      $ zombie_view_radius
      $ max_player_count
      $ time_limit
      $ tick_delta
      $ style
      $ staircases_per_floor
      $ number_of_floor
      $ window_probability
      $ repair)
  ;;

  let server_url_term =
    let url =
      Arg.(
        value
        & opt (some string) None
        & info
            [ "u"; "server-url" ]
            ~docv:"URL"
            ~doc:"Server URL (default: ZAMLBIE_SERVER_URL env var, or the public server)")
    in
    let local =
      Arg.(
        value
        & flag
        & info
            [ "l"; "local" ]
            ~doc:("Play on a server of this machine, at " ^ Config.local_server_url))
    in
    Term.(
      const (fun url local -> if local then Some Config.local_server_url else url)
      $ url
      $ local)
  ;;

  let join_term =
    let game_id =
      Arg.(
        required
        & pos 0 (some int) None
        & info [] ~docv:"GAME_ID" ~doc:"Join a game with the specified ID")
    in
    Term.(const (fun server_url id -> { command = Join id; server_url }) $ server_url_term $ game_id)
  ;;

  let create_term =
    Term.(
      const (fun server_url config -> { command = Create config; server_url })
      $ server_url_term
      $ game_config_term)
  ;;

  let test_term =
    Term.(
      const (fun server_url config -> { command = Test config; server_url })
      $ server_url_term
      $ game_config_term)
  ;;

  let list_term = Term.(const (fun server_url -> { command = List; server_url }) $ server_url_term)

  let join_cmd =
    let info = Cmd.info "join" ~doc:"Join a game by ID" in
    Cmd.v info join_term
  ;;

  let create_cmd =
    let info = Cmd.info "create" ~doc:"Create a new game with custom parameters" in
    Cmd.v info create_term
  ;;

  let test_cmd =
    let info = Cmd.info "test" ~doc:"Run an offline test game with custom parameters" in
    Cmd.v info test_term
  ;;

  let list_cmd =
    let info = Cmd.info "list" ~doc:"List available lobbies waiting for players" in
    Cmd.v info list_term
  ;;

  let main_cmd =
    let info = Cmd.info "client" ~version:"1.0" ~doc:"Multiplayer game client" in
    Cmd.group info [ join_cmd; create_cmd; test_cmd; list_cmd ]
  ;;
end

let parse_args () : parsed_args =
  match Cmd.eval_value main_cmd with
  | Ok (`Ok args) -> args
  | Ok `Version | Ok `Help -> exit 0
  | Error _ -> exit 1
;;
