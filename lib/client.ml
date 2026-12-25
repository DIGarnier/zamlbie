open Notty
open Eio.Std

open struct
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
    World.fog_cell Theme.default ~alpha:(Base.Float.clamp_exn fog_alpha ~min:0.6 ~max:1.0)
  ;;

  let render ?(status = "") terminal view =
    let window_width = (2 * View.max_offset) + 1 in
    let window_height = window_width in
    let center_x, center_y = (window_width / 2, window_height / 2) in
    let theme = Theme.of_floor (View.floor view) in
    let tiles = Array.make_matrix window_width window_height None in
    View.iter view ~f:(fun ~x ~y tile ->
      let x = x + center_x
      and y = y + center_y in
      if x >= 0 && x < window_width && y >= 0 && y < window_height
      then tiles.(x).(y) <- Some tile);
    let cell x y =
      match tiles.(x).(y) with
      | Some tile -> World.tile_cell theme tile
      | None -> create_animated_fog (x - center_x) (y - center_y) center_x center_y
    in
    (* Neighbours that look the same share one escape sequence. *)
    let rec row y x acc =
      if x = window_width
      then I.hcat (List.rev acc)
      else (
        let ((attr, char) as first) = cell x y in
        let rec until x' =
          if x' < window_width && cell x' y = first then until (x' + 1) else x'
        in
        let next = until (x + 1) in
        row y next (I.uchar attr char ((next - x) * 2) 1 :: acc))
    in
    let image = I.vcat (List.init window_height (fun y -> row y 0 [])) in
    Notty_eio.Term.image terminal I.(image <-> string A.empty status)
  ;;
end

open struct
  (* Text from the server could contain escape codes, which must not reach the
     terminal. *)
  let printable text = String.map (fun c -> if c < ' ' || c = '\127' then '?' else c) text
end

(** A readable line about an exception. *)
let explain exn =
  let text =
    match exn with
    | Failure reason | Invalid_argument reason -> reason
    | End_of_file -> "the input ended"
    | exn -> Printexc.to_string exn
  in
  printable (String.concat " " (List.map String.trim (String.split_on_char '\n' text)))
;;

let create_game ~env ~server_url config =
  let url = server_url ^ "/create_game" in
  (* Use 60 second timeout for create_game to handle cold startup *)
  match Network.HttpClient.post ~env ~timeout:60.0 url (`CreateGame config) with
  | Ok (`GameCreated game_id) -> Ok game_id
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
              (printable lobby.config_preview))
         lobbies;
       print_endline "\nUse: dune exec client -- join <game_id>")
  | Ok (`HttpError msg) -> failwith msg
  | Ok _ -> failwith "unexpected response type"
  | Error err -> failwith ("cannot fetch lobbies: " ^ Httpc.Raw_client.show_error err)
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

  let receive : type phase. Ws.Client.t -> phase Protocol.phase -> phase received =
    fun conn phase ->
    match Ws.Client.receive conn with
    | Closed -> Closed
    | Message text ->
      (match Protocol.decode phase text with
       | Ok event -> Received event
       | Error reason -> Broken reason)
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
  let play ~env ~game_id conn =
    let status = Printf.sprintf "Game %d - arrows to move, ESC to quit" game_id in
    with_terminal ~env (fun terminal events ->
      (* Only the newest view is worth drawing. *)
      let latest = Latest.create () in
      let last = ref None in
      let rec draw () =
        render ~status terminal (Latest.await latest);
        draw ()
      in
      let rec show_updates () =
        match receive conn Protocol.Playing with
        | Received (Update view) ->
          last := Some view;
          Latest.put latest view;
          show_updates ()
        | Received (Game_over winner) -> Won winner
        | Closed -> Disconnected
        | Broken reason -> Failed reason
      in
      let rec send_moves () =
        match Eio.Stream.take events with
        | `Key (`Arrow move, _) ->
          Ws.Client.send conn (Protocol.encode_command (Move move));
          send_moves ()
        | `Key (`Escape, []) | `Key (`ASCII 'C', [ `Ctrl ]) -> Quit
        | `Resize ->
          Option.iter (Latest.put latest) !last;
          send_moves ()
        | _ -> send_moves ()
      in
      let clock = Eio.Stdenv.mono_clock env in
      let rec watch_server () =
        Eio.Time.Mono.sleep clock 10.;
        if Ws.Client.check_alive conn then watch_server () else Disconnected
      in
      Fiber.any [ show_updates; send_moves; draw; watch_server ])
  ;;
end

let join_game ~env ~sw ~server_url game_id =
  let uri = Uri.of_string (server_url ^ "/join/" ^ Int.to_string game_id) in
  (* Long enough for a hosted server to wake up. *)
  let conn, answer =
    match
      Eio.Time.with_timeout (Eio.Stdenv.clock env) 60. (fun () ->
        let conn = Ws.Client.connect ~sw ~env uri in
        Ok (conn, receive conn Protocol.Joining))
    with
    | Ok answered -> answered
    | exception Ws.Client.Refused { status; body } ->
      let reason =
        match Message.http_response_of_string body with
        | `HttpError reason -> reason
        | `Lobbies _ | `GameCreated _ -> body
        | exception (Yojson.Json_error _ | Atdgen_runtime.Oj_run.Error _) ->
          Printf.sprintf "%d %s" status body
      in
      failwith ("joining the game failed: " ^ reason)
    | Error `Timeout -> failwith "the server does not answer"
  in
  (match answer with
   | Received (Rejected reason) -> failwith ("joining the game failed: " ^ reason)
   | Closed -> failwith "joining the game failed: disconnected from server"
   | Broken reason -> failwith ("the server sent something wrong: " ^ reason)
   | Received (Joined _) ->
     (* The terminal is restored when [play] returns; safe to print. *)
     (match play ~env ~game_id conn with
      | Won Human -> print_endline "Humans won!"
      | Won Zombie -> print_endline "Zombies won!"
      | Quit -> ()
      | Disconnected -> failwith "disconnected from server"
      | Failed reason -> failwith ("the server sent something wrong: " ^ reason)));
  Ws.Client.close conn
;;

let offline_game ~env config =
  match Rules.validate config with
  | Error reason -> failwith ("invalid game settings: " ^ reason)
  | Ok rules ->
    let id = 0 in
    let canvas = Game.canvas () in
    with_terminal ~env (fun terminal events ->
      let rec loop game =
        Option.iter (render terminal) (Game.view game canvas id);
        wait_for_move game
      and wait_for_move game =
        match Eio.Stream.take events with
        | `Resize -> loop game
        | `Key (`Arrow move, _) -> loop (Game.step game ~moves:(fun _ -> Some move))
        | `Key (`Escape, []) | `Key (`ASCII 'C', [ `Ctrl ]) -> ()
        | _ -> wait_for_move game
      in
      loop (Game.start ~rng:(Random.State.make_self_init ()) rules [ id ]))
;;
