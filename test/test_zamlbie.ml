(* End-to-end smoke test: starts the real server in-process (on a free
   port), then drives it through the real HTTP and websocket client stacks —
   create a game, list lobbies, join with two players, move around, and play
   until the game ends on the time limit. *)

open Zamlbie

(* Ask the OS for a free port: with a fixed one, a run can find the socket of
   the previous run still being torn down by the kernel. *)
let test_port =
  let socket = Unix.socket PF_INET SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close socket)
    (fun () ->
      Unix.bind socket (ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname socket with
      | ADDR_INET (_, port) -> port
      | ADDR_UNIX _ -> assert false)
;;

let test_config : Game_t.config =
  { Config.default_game_config with
    max_player_count = 2;
    time_limit = 3;
    tick_delta = 0.05;
    width = 10;
    height = 10;
    number_of_floor = 1;
    walls_per_floor = 2;
    staircases_per_floor = 0
  }
;;

let check name condition = if not condition then failwith ("check failed: " ^ name)

module Ws_conn = struct
  let receive conn phase =
    match Ws.Client.receive conn with
    | Closed -> failwith "connection closed by the server"
    | Message message ->
      (match Protocol.decode phase message with
       | Ok event -> event
       | Error reason -> failwith reason)
  ;;

  let send conn command = Ws.Client.send conn (Protocol.encode_command command)
end

let expect_joined conn =
  match Ws_conn.receive conn Joining with
  | Joined id -> id
  | Rejected reason -> failwith ("unexpectedly rejected: " ^ reason)
;;

let expect_rejected conn =
  match Ws_conn.receive conn Joining with
  | Joined _ -> failwith "expected to be rejected"
  | Rejected reason -> reason
;;

let rec play conn ~moves_left =
  match Ws_conn.receive conn Playing with
  | Update _ ->
    if moves_left > 0 then Ws_conn.send conn (Move `Up);
    play conn ~moves_left:(moves_left - 1)
  | Game_over winner -> winner
;;

(* Joining a running game is refused at once, not at its next tick. *)
let check_slow_tick env server_url =
  let config = { test_config with max_player_count = 1; tick_delta = 60. } in
  match Network.HttpClient.post ~env (server_url ^ "/create_game") (`CreateGame config) with
  | Ok (`GameCreated game_id) ->
    let uri = Uri.of_string (server_url ^ "/join/" ^ string_of_int game_id) in
    Eio.Switch.run (fun sw ->
      let player = Ws.Client.connect ~sw ~env uri in
      let (_ : int) = expect_joined player in
      let late = Ws.Client.connect ~sw ~env uri in
      Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 2. (fun () ->
        check "reason" (expect_rejected late = "Game already started!"));
      Ws.Client.close late;
      Ws.Client.close player);
    let rec await_end () =
      if Option.is_some (Match.find game_id)
      then (
        Eio.Time.sleep (Eio.Stdenv.clock env) 0.05;
        await_end ())
    in
    Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 5. await_end;
    Eio.Time.sleep (Eio.Stdenv.clock env) 0.05
  | Ok _ -> failwith "unexpected response to /create_game"
  | Error e -> failwith (Httpc.Raw_client.show_error e)
;;

(* Once the first domain has enough to do, a match and the connections of its players go to
   another one. *)
let check_other_domain env server_url ~play_full_game =
  let create config =
    match Network.HttpClient.post ~env (server_url ^ "/create_game") (`CreateGame config) with
    | Ok (`GameCreated game_id) -> game_id
    | Ok _ -> failwith "unexpected response to /create_game"
    | Error e -> failwith (Httpc.Raw_client.show_error e)
  in
  let demanding =
    { test_config with max_player_count = 1000; width = 40; height = 40; tick_delta = 0.01 }
  in
  let home game_id = Option.map Match.home (Match.find game_id) in
  let home_of_demanding = home (create demanding) in
  let game_id = create test_config in
  check "home of a demanding match" (home_of_demanding = Some 0);
  if Domain.recommended_domain_count () > 1 then check "home" (home game_id = Some 1);
  let (_ : Game.role) = play_full_game game_id in
  ()
;;

let run_test env =
  let server_url = Printf.sprintf "http://127.0.0.1:%d" test_port in
  (* Lobby list starts empty. *)
  (match Network.HttpClient.get ~env (server_url ^ "/lobbies") with
   | Ok (`Lobbies lobbies) -> check "no lobbies initially" (lobbies = [])
   | Ok _ -> failwith "unexpected response to /lobbies"
   | Error e -> failwith (Httpc.Raw_client.show_error e));
  (* Create a game. *)
  let game_id =
    match
      Network.HttpClient.post ~env (server_url ^ "/create_game") (`CreateGame test_config)
    with
    | Ok (`GameCreated game_id) -> game_id
    | Ok _ -> failwith "unexpected response to /create_game"
    | Error e -> failwith (Httpc.Raw_client.show_error e)
  in
  (* It shows up as a waiting lobby. *)
  (match Network.HttpClient.get ~env (server_url ^ "/lobbies") with
   | Ok (`Lobbies [ lobby ]) ->
     check "lobby id" (lobby.Game_t.game_id = game_id);
     check "lobby players" (lobby.current_players = 0)
   | Ok _ -> failwith "expected exactly one lobby"
   | Error e -> failwith (Httpc.Raw_client.show_error e));
  (* Joining a nonexistent game is rejected. *)
  Eio.Switch.run (fun sw ->
    let bad =
      Ws.Client.connect ~sw ~env (Uri.of_string (server_url ^ "/join/424242"))
    in
    check "unknown game" (expect_rejected bad = "Game not found!");
    Ws.Client.close bad);
  (* A player joining then leaving before the game starts frees the slot. *)
  Eio.Switch.run (fun sw ->
    let early =
      Ws.Client.connect
        ~sw
        ~env
        (Uri.of_string (server_url ^ "/join/" ^ string_of_int game_id))
    in
    let (_ : int) = expect_joined early in
    Ws.Client.close early);
  let rec await_empty_lobby retries =
    if retries = 0 then failwith "lobby never returned to 0 players";
    match Network.HttpClient.get ~env (server_url ^ "/lobbies") with
    | Ok (`Lobbies [ lobby ]) when lobby.Game_t.current_players = 0 -> ()
    | Ok (`Lobbies [ _ ]) ->
      Eio.Time.sleep (Eio.Stdenv.clock env) 0.1;
      await_empty_lobby (retries - 1)
    | Ok _ -> failwith "expected exactly one lobby after early leave"
    | Error e -> failwith (Httpc.Raw_client.show_error e)
  in
  await_empty_lobby 20;
  (* Run two full games concurrently; each starts when full and runs to the time limit. *)
  let play_full_game game_id =
    Eio.Switch.run (fun sw ->
      let join () =
        Ws.Client.connect
          ~sw
          ~env
          (Uri.of_string (server_url ^ "/join/" ^ string_of_int game_id))
      in
      let p1 = join () in
      let id1 = expect_joined p1 in
      let p2 = join () in
      let id2 = expect_joined p2 in
      check "distinct player ids" (id1 <> id2);
      let winner1, winner2 =
        Eio.Fiber.pair (fun () -> play p1 ~moves_left:5) (fun () -> play p2 ~moves_left:5)
      in
      check "both players see the same winner" (winner1 = winner2);
      Ws.Client.close p1;
      Ws.Client.close p2;
      winner1)
  in
  let second_game_id =
    match
      Network.HttpClient.post ~env (server_url ^ "/create_game") (`CreateGame test_config)
    with
    | Ok (`GameCreated game_id) -> game_id
    | Ok _ -> failwith "unexpected response to /create_game"
    | Error e -> failwith (Httpc.Raw_client.show_error e)
  in
  let winner_a, winner_b =
    Eio.Fiber.pair
      (fun () -> play_full_game game_id)
      (fun () -> play_full_game second_game_id)
  in
  (match (winner_a, winner_b) with
   | (Human | Zombie), (Human | Zombie) -> ());
  check_slow_tick env server_url;
  check_other_domain env server_url ~play_full_game;
  (* The finished game no longer appears in the lobby list. *)
  (match Network.HttpClient.get ~env (server_url ^ "/lobbies") with
   | Ok (`Lobbies lobbies) ->
     (* But for the demanding one, which nobody has joined. *)
     check
       "no lobbies after game over"
       (List.for_all (fun (lobby : Game_t.lobby_info) -> lobby.max_players = 1000) lobbies)
   | Ok _ -> failwith "unexpected response to /lobbies"
   | Error e -> failwith (Httpc.Raw_client.show_error e));
  print_endline "all checks passed"
;;

let () =
  (* The server blocks its domain, so run it in its own and don't join it:
     the test exits the process when the checks are done.

     OxCaml's multidomain alerts don't apply here: the environment is only
     mutated before the second domain exists, and that domain is the only one
     the test spawns itself. *)
  Unix.putenv "PORT" (string_of_int test_port);
  Unix.putenv "ZAMLBIE_SERVER_INTERFACE" "127.0.0.1";
  let run_server () =
    (* The domain is never joined, so an exception would otherwise be lost. *)
    try Server.run () with
    | exn ->
      prerr_endline ("server crashed: " ^ Printexc.to_string exn);
      exit 1
  in
  let (_ : unit Domain.t) = Domain.spawn run_server in
  Unix.sleepf 0.5;
  Eio_main.run run_test;
  exit 0
[@@alert "-unsafe_multidomain-do_not_spawn_domains"]
;;
