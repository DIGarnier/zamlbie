(* What the server writes with one library, the page must read with another one. *)

let responses : Message.http_response list =
  let lobby game_id config_preview : Game_t.lobby_info =
    { game_id; current_players = 1; max_players = 12; config_preview }
  in
  [ `Lobbies [];
    `Lobbies [ lobby 0 ""; lobby 999_999 "20x20, \"maze\"\n\\ \xc3\xa9 \xe2\x86\x99 \xf0\x9f\xa7\x9f" ];
    `GameCreated 0;
    `GameCreated 123_456;
    `HttpError "";
    `HttpError "width must be between 1 and 2, not \"3\"\t<b>"
  ]
;;

let wrong =
  [ ""; "null"; "7"; "[]"; "{}"; "<html>"; "[\"Lobbies\"]"; "[\"Lobbies\",7]"; "[\"Lobbies\",[null]]";
    "[\"Lobbies\",[{\"game_id\":1}]]"; "[\"GameCreated\",\"1\"]"; "[\"GameCreated\",1.5]";
    "[\"HttpError\",null]"; "[\"Else\",1]"; "[\"GameCreated\",1"
  ]
;;

let configs =
  let config = Rules.default_config in
  let others =
    { config with
      human_view_radius = 1; zombie_view_radius = 2; width = 30; height = 31; max_player_count = 12;
      time_limit = 61; tick_delta = 0.1; staircases_per_floor = 4; number_of_floor = 5;
      window_probability = 1.
    }
  in
  List.concat_map
    (fun map ->
      List.concat_map
        (fun (repair, _) -> [ { config with map; repair }; { others with map; repair } ])
        Repair.kinds)
    [ `Rooms; `Maze; `Cave; `Warehouse; `Open; `Mixed ]
;;

let () =
  List.iter
    (fun config ->
      assert (Message.http_request_of_string (Answers.to_create config) = `CreateGame config))
    configs;
  List.iter
    (fun response ->
      assert (Answers.response (Message.string_of_http_response response) = Some response))
    responses;
  List.iter (fun text -> assert (Answers.response text = None)) wrong;
  let servers urls =
    let servers = List.map (fun url -> { Servers_t.name = "main"; url }) urls in
    Servers_j.string_of_server_list { protocol = 1; servers }
  in
  assert (Answers.first_server (servers [ "https://a.b/"; "https://c.d" ]) = Some "https://a.b/");
  assert (Answers.first_server (servers []) = None);
  List.iter (fun text -> assert (Answers.first_server text = None)) wrong
;;
