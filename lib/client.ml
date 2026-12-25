open Notty
open Eio.Std

open struct
  module Map = Map.Make (struct
      type t = int * int

      let compare = Stdlib.compare
    end)

  let create_animated_fog x y center_x center_y =
    let time = Unix.time () in
    let noise_x = float_of_int (x + center_x) in
    let noise_y = float_of_int (y + center_y) in
    let noise_value =
      (sin ((time *. 0.5) +. (noise_x *. 0.1) +. (noise_y *. 0.1)) *. 0.1)
      +. (sin ((time *. 0.3) +. (noise_x *. 0.05)) *. 0.05)
      +. (cos ((time *. 0.7) +. (noise_y *. 0.08)) *. 0.03)
    in
    let fog_alpha = 0.8 +. noise_value in
    (`Fog, Base.Float.clamp_exn fog_alpha ~min:0.6 ~max:1.0, `Default)
  ;;

  let render_relative terminal entities =
    let window_height, window_width = (21, 21) in
    let center_x, center_y = (window_width / 2, window_height / 2) in
    let entities_set =
      Map.of_list
        (List.map
           (fun entity -> ((entity.Game_t.x, entity.Game_t.y), entity))
           entities)
    in
    let image =
      I.tabulate (window_width * 2) window_height
      @@ fun wx wy ->
      let wx = wx / 2 in
      let x = wx - center_x in
      let y = wy - center_y in
      let tile, alpha, theme_name =
        match Map.find_opt (x, y) entities_set with
        | Some { entity_type; theme; _ } ->
          (* Server sent an entity for this position - render with distance-based alpha *)
          let tile =
            match entity_type with
            | `Player player_type -> (player_type :> World.tile)
            | `Environment env_type -> (env_type :> World.tile)
          in
          (tile, 1.0, theme)
        | None ->
          (* No entity sent by server for this position - render animated fog *)
          create_animated_fog x y center_x center_y
      in
      World.render_tile theme_name tile ~alpha
    in
    Notty_eio.Term.image terminal image
  ;;
end

let create_game ~env ~server_url config =
  let url = server_url ^ "/create_game" in
  (* Use 60 second timeout for create_game to handle cold startup *)
  match Network.HttpClient.post ~env ~timeout:60.0 url (`CreateGame config) with
  | Ok (`GameCreated game) -> Ok game
  | Ok (`HttpError msg) -> Error (`ClientError (400, msg))
  | Ok _ -> Error (`UnexpectedError (500, "Invalid response type"))
  | Error err -> Error err
;;

let list_lobbies ~env ~server_url () =
  let url = server_url ^ "/lobbies" in
  (* Use default 10 second timeout for list_lobbies *)
  match Network.HttpClient.get ~env ~timeout:10.0 url with
  | Ok (`Lobbies lobbies) ->
    (match lobbies with
     | [] -> print_endline "No lobbies available."
     | _ ->
       print_endline "Available Lobbies:";
       List.iter
         (fun (lobby : Game_t.lobby_info) ->
            Printf.printf
              "Game %d: %d/%d players (%s)\n"
              lobby.game_id
              lobby.current_players
              lobby.max_players
              lobby.config_preview)
         lobbies;
       print_endline "\nUse: dune exec client -- join <game_id>")
  | Ok (`HttpError msg) -> Printf.printf "Server error: %s\n" msg
  | Ok _ -> Printf.printf "Unexpected response type\n"
  | Error err ->
    Printf.printf "Error fetching lobbies: %s\n" (Httpc.Raw_client.show_error err)
;;

open struct
  (* How a game ended for this client. *)
  type outcome =
    | Won of Game.role
    | Quit
    | Disconnected
    | Failed of string

  (* What to do with something the server sent, in a phase of the protocol. *)
  type 'phase received =
    | Received of 'phase Protocol.event
    | Closed
    | Broken of string

  let rec receive : type phase. Ws.Client.t -> phase Protocol.phase -> phase received =
    fun conn phase ->
    match Ws.Client.receive conn with
    | Closed -> Closed
    | Message text ->
      (match Protocol.decode phase text with
       | Event event -> Received event
       | Ignored -> receive conn phase
       | Invalid reason -> Broken reason)
  ;;

  let with_terminal ~env f =
    let events = Eio.Stream.create 64 in
    Notty_eio.Term.run
      ~input:(Eio.Stdenv.stdin env)
      ~output:(Eio.Stdenv.stdout env)
      ~on_event:(fun event -> Eio.Stream.add events event)
      (fun terminal -> f terminal events)
  ;;

  (* One fiber renders whatever the server sends, the other forwards key presses.
     The first to finish decides the outcome. *)
  let play ~env conn =
    with_terminal ~env (fun terminal events ->
      let rec show_updates () =
        match receive conn Protocol.Playing with
        | Received (Update game) ->
          render_relative terminal game.entities;
          show_updates ()
        | Received (Game_over winner) -> Won winner
        | Closed -> Disconnected
        | Broken reason -> Failed reason
      in
      let rec send_moves () =
        match Eio.Stream.take events with
        | `Key (`Arrow move, []) ->
          Ws.Client.send conn (Protocol.encode_command (`Move move));
          send_moves ()
        | `Key (`Escape, []) -> Quit
        | _ -> send_moves ()
      in
      Fiber.first show_updates send_moves)
  ;;
end

let join_game ~env ~sw ~server_url game_id =
  let uri = Uri.of_string (server_url ^ "/join/" ^ Int.to_string game_id) in
  let conn = Ws.Client.connect ~sw ~env uri in
  (match receive conn Protocol.Joining with
   | Received (Rejected reason) -> print_endline ("Joining game failed: " ^ reason)
   | Closed -> print_endline "Joining game failed: disconnected from server."
   | Broken reason -> failwith reason
   | Received (Joined _) ->
     (* The terminal is restored when [play] returns; safe to print. *)
     (match play ~env conn with
      | Won role -> print_endline (Message.string_of_character_type role ^ " won!")
      | Quit -> ()
      | Disconnected -> print_endline "Disconnected from server."
      | Failed reason -> failwith reason));
  Ws.Client.close conn
;;

let offline_game ~env config =
  match Rules.validate config with
  | Error reason -> print_endline ("Invalid game settings: " ^ reason)
  | Ok rules ->
    let id = 0 in
    let visibility = Visibility.create rules in
    with_terminal ~env (fun terminal events ->
      let rec loop game =
        Option.iter (render_relative terminal) (Game.view game visibility id);
        wait_for_move game
      and wait_for_move game =
        match Eio.Stream.take events with
        | `Key (`Arrow move, []) -> loop (Game.step game ~moves:(fun _ -> Some move))
        | `Key (`Escape, []) -> ()
        | _ -> wait_for_move game
      in
      loop (Game.start ~rng:(Random.State.make_self_init ()) rules [ id ]))
;;
