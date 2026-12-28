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
    map = `Mixed;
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

(* Tries to join, and returns the status and the reason of the refusal. *)
let expect_refused ~env uri =
  Eio.Switch.run (fun sw ->
    match Ws.Client.connect ~sw ~env uri with
    | (_ : Ws.Client.t) -> failwith "expected to be refused"
    | exception Ws.Client.Refused { status; body } ->
      (match Message.http_response_of_string body with
       | `HttpError reason -> (status, reason)
       | _ -> failwith "unexpected body of a refusal"))
;;

let rec play conn ~moves_left =
  match Ws_conn.receive conn Playing with
  | Waiting _ -> play conn ~moves_left
  | Update _ ->
    if moves_left > 0 then Ws_conn.send conn (Move `Up);
    play conn ~moves_left:(moves_left - 1)
  | Game_over standing -> standing.result
;;

let check_playing_alone env server_url =
  let config = { test_config with max_player_count = 1 } in
  match Network.HttpClient.post ~env (server_url ^ "/create_game") (`CreateGame config) with
  | Error (`ClientError (400, _)) -> ()
  | Ok _ | Error _ -> failwith "a game for one player should be refused"
;;

(* Joining a running game is refused at once, not at its next tick. *)
let check_slow_tick env server_url =
  let config = { test_config with max_player_count = 2; tick_delta = 60. } in
  match Network.HttpClient.post ~env (server_url ^ "/create_game") (`CreateGame config) with
  | Ok (`GameCreated game_id) ->
    let uri = Uri.of_string (server_url ^ "/join/" ^ string_of_int game_id) in
    Eio.Switch.run (fun sw ->
      let players =
        List.init 2 (fun _ ->
          let player = Ws.Client.connect ~sw ~env uri in
          let (_ : int) = expect_joined player in
          player)
      in
      Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 2. (fun () ->
        check "reason" (expect_refused ~env uri = (409, "Game already started!")));
      List.iter Ws.Client.close players)
  | Ok _ -> failwith "unexpected response to /create_game"
  | Error e -> failwith (Httpc.Raw_client.show_error e)
;;

(* Once the first worker has enough to do, matches go to another one. *)
let check_other_worker env server_url ~play_full_game =
  let create config =
    match Network.HttpClient.post ~env (server_url ^ "/create_game") (`CreateGame config) with
    | Ok (`GameCreated game_id) -> game_id
    | Ok _ -> failwith "unexpected response to /create_game"
    | Error e -> failwith (Httpc.Raw_client.show_error e)
  in
  let demanding =
    { test_config with max_player_count = 1000; width = 64; height = 64; tick_delta = 0.01 }
  in
  let (_ : int) = create demanding in
  let (_ : Game.result) = play_full_game (create test_config) in
  ()
;;

(* Views tell how far the player went since the last one that they got, not those that
   they missed. On a small and empty map they always see the edges, which tell where they
   really are. *)
let check_motions env =
  let clock = Eio.Stdenv.mono_clock env in
  let config =
    { test_config with
      max_player_count = 3;
      number_of_floor = 3;
      staircases_per_floor = 2;
      map = `Open;
      width = 9;
      height = 8;
      human_view_radius = 60;
      zombie_view_radius = 60;
      tick_delta = 0.01;
      time_limit = 1
    }
  in
  let rules = Result.get_ok (Rules.validate config) in
  let steps = ref 0
  and stops = ref 0
  and jumps = ref 0
  and climbs = ref 0 in
  let position view =
    let left = ref min_int
    and top = ref min_int in
    View.iter view ~f:(fun ~x ~y tile ->
      if tile = Wall
      then (
        if y = 0 && x < 0 then left := x;
        if x = 0 && y < 0 then top := y));
    check "edges are seen" (!left > min_int && !top > min_int);
    (- !left, - !top)
  in
  let take_part seat =
    let last = ref None in
    let got view =
      let ((x, y) as pos) = position view in
      (match (View.motion view, !last) with
       | Elsewhere _, _ -> check "the game goes on" (!last = None)
       | Moved _, None -> failwith "moved from nowhere"
       | Moved { dx; dy }, Some ((from_x, from_y), floor) ->
         check "moved as told" ((x, y) = (from_x + dx, from_y + dy));
         if floor <> View.floor view then incr climbs;
         (match abs dx + abs dy with
          | 0 -> incr stops
          | 1 -> incr steps
          | _ -> incr jumps));
      last := Some (pos, View.floor view)
    in
    (* Sometimes sent at once, as when the connection has nothing else to send. *)
    Match.Seat.set_send_now seat (fun builder ->
      let is_sent = Random.int 3 = 0 in
      if is_sent then got (View.Builder.finish builder);
      is_sent);
    let rec watch () =
      match Match.Seat.next_screen seat with
      | View view ->
        got view;
        Eio.Time.Mono.sleep clock (Random.float 0.05);
        watch ()
      | Waiting { here; seats; _ } ->
        check "a free seat" (here < seats && !last = None);
        watch ()
      | Game_over _ | Aborted -> ()
    in
    let rec walk () =
      Match.Seat.move seat (List.nth [ `Up; `Down; `Left; `Right ] (Random.int 4));
      Eio.Time.Mono.sleep clock (Random.float 0.03);
      walk ()
    in
    Eio.Fiber.first watch walk
  in
  let play_match () =
    let game_match =
      Match.create ~clock ~canvas:(Game.canvas ()) ~notify:ignore rules
    in
    let join () = check "joined" (Result.is_ok (Match.with_seat game_match take_part)) in
    Eio.Fiber.all
      [ (fun () -> Match.run ~clock ~on_tick:(fun ~late:_ -> ()) game_match); join; join; join ]
  in
  Eio.Fiber.all (List.init 40 (fun _ -> play_match));
  List.iter
    (fun (what, count) -> check (Printf.sprintf "enough %s: %d" what !count) (!count > 20))
    [ ("steps", steps); ("stops", stops); ("jumps", jumps); ("climbs", climbs) ]
;;

let run_test env =
  check_motions env;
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
  check
    "unknown game"
    (expect_refused ~env (Uri.of_string (server_url ^ "/join/424242"))
     = (404, "Game not found!"));
  check
    "no game id"
    (expect_refused ~env (Uri.of_string (server_url ^ "/join/x")) = (400, "Invalid game id"));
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
      let result1, result2 =
        Eio.Fiber.pair (fun () -> play p1 ~moves_left:5) (fun () -> play p2 ~moves_left:5)
      in
      check "the same counts for both" ({ result1 with fate = result2.fate; catches = result2.catches } = result2);
      check "one of each" ((result1.fate = First_zombie) <> (result2.fate = First_zombie));
      Ws.Client.close p1;
      Ws.Client.close p2;
      result1)
  in
  let second_game_id =
    match
      Network.HttpClient.post ~env (server_url ^ "/create_game") (`CreateGame test_config)
    with
    | Ok (`GameCreated game_id) -> game_id
    | Ok _ -> failwith "unexpected response to /create_game"
    | Error e -> failwith (Httpc.Raw_client.show_error e)
  in
  let result_a, result_b =
    Eio.Fiber.pair
      (fun () -> play_full_game game_id)
      (fun () -> play_full_game second_game_id)
  in
  List.iter
    (fun ({ escaped; infected; left_behind; _ } : Game.result) ->
      (* There is no time to repair anything. *)
      check "one human" (escaped = 0 && infected + left_behind = 1))
    [ result_a; result_b ];
  check_playing_alone env server_url;
  check_slow_tick env server_url;
  check_other_worker env server_url ~play_full_game;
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
