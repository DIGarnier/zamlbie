open Notty
open Eio.Std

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

open struct
  (* A free host puts a server to sleep when nobody plays, and takes about a minute to wake
     it up. *)
  let patience = 120.

  (* Does what needs an answer from the server, and explains the wait if there is one. *)
  let while_it_wakes_up ~env f =
    let explain () =
      Eio.Time.sleep (Eio.Stdenv.clock env) 3.;
      prerr_endline "Waking up the server, this can take a minute or two...";
      Fiber.await_cancel ()
    in
    Fiber.first f explain
  ;;
end

let create_game ~env ~server_url config =
  let url = server_url ^ "/create_game" in
  match
    while_it_wakes_up ~env (fun () ->
      Network.HttpClient.post ~env ~timeout:patience url (`CreateGame config))
  with
  | Ok (`GameCreated game_id) -> Ok game_id
  | Ok (`HttpError msg) -> Error (`ClientError (400, msg))
  | Ok _ -> Error (`UnexpectedError (500, "Invalid response type"))
  | Error err -> Error err
;;

let list_lobbies ~env ~server_url () =
  let url = server_url ^ "/lobbies" in
  match
    while_it_wakes_up ~env (fun () -> Network.HttpClient.get ~env ~timeout:patience url)
  with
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

  let render ~status ~progress terminal scene =
    let columns, rows = Notty_eio.Term.size terminal in
    (* The last line is for the status. *)
    let picture = Picture.draw ~progress scene ~width:columns ~height:(2 * (rows - 1)) in
    let status =
      if progress < 1. || Picture.shows picture scene
      then status
      else "Make the terminal larger to see everything. " ^ status
    in
    Notty_eio.Term.image terminal I.(Picture.to_image picture <-> string A.empty status)
  ;;

  (* Shows the views it is given. Moves are short enough to be over before most ticks: what
     is on the screen must not be late. *)
  module Screen = struct
    let move_duration = 0.2
    let frame_duration = 1. /. 30.

    type t =
      { clock : Eio.Time.Mono.ty r;
        terminal : Notty_eio.Term.t;
        status : string;
        mutable scene : Scene.t option;
        (* Only the newest scene is worth drawing. With when it was received. *)
        latest : (Scene.t * Mtime.t) Latest.t
      }

    let create ~env ~status terminal =
      { clock = Eio.Stdenv.mono_clock env;
        terminal;
        status;
        scene = None;
        latest = Latest.create ()
      }
    ;;

    let show t view =
      let scene = Scene.of_view ?before:t.scene view in
      t.scene <- Some scene;
      Latest.put t.latest (scene, Eio.Time.Mono.now t.clock)
    ;;

    let redraw t =
      Option.iter (fun scene -> Latest.put t.latest (scene, Mtime.min_stamp)) t.scene
    ;;

    let is_still scene =
      List.for_all
        (fun ({ x; y; from_x; from_y; _ } : Scene.character) -> x = from_x && y = from_y)
        (Scene.characters scene)
    ;;

    (* Never returns. *)
    let rec draw t =
      let scene, start = Latest.await t.latest in
      let rec animate () =
        let elapsed = Mtime.span start (Eio.Time.Mono.now t.clock) in
        let elapsed = Mtime.Span.to_float_ns elapsed /. 1e9 in
        let progress =
          if is_still scene then 1. else Float.min 1. (elapsed /. move_duration)
        in
        render ~status:t.status ~progress t.terminal scene;
        if progress < 1.
        then (
          Eio.Time.Mono.sleep t.clock frame_duration;
          if Latest.is_empty t.latest then animate ())
      in
      animate ();
      draw t
    ;;
  end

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
      let screen = Screen.create ~env ~status terminal in
      let rec show_updates () =
        match receive conn Protocol.Playing with
        | Received (Update view) ->
          Screen.show screen view;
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
          Screen.redraw screen;
          send_moves ()
        | _ -> send_moves ()
      in
      let clock = Eio.Stdenv.mono_clock env in
      let rec watch_server () =
        Eio.Time.Mono.sleep clock 10.;
        if Ws.Client.check_alive conn then watch_server () else Disconnected
      in
      Fiber.any [ show_updates; send_moves; (fun () -> Screen.draw screen); watch_server ])
  ;;
end

let join_game ~env ~sw ~server_url game_id =
  let uri = Uri.of_string (server_url ^ "/join/" ^ Int.to_string game_id) in
  let conn, answer =
    match
      while_it_wakes_up ~env (fun () ->
        Eio.Time.with_timeout (Eio.Stdenv.clock env) patience (fun () ->
          let conn = Ws.Client.connect ~sw ~env uri in
          Ok (conn, receive conn Protocol.Joining)))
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
      let screen = Screen.create ~env ~status:"Arrows to move, ESC to quit" terminal in
      let position (game : Game.t) =
        Option.map
          (fun (player : Game.player) -> player.pos)
          (List.find_opt (fun (player : Game.player) -> player.id = id) game.players)
      in
      let rec show ?last_seen_from game =
        Option.iter (Screen.show screen) (Game.view ?last_seen_from game canvas id);
        wait_for_move game
      and wait_for_move game =
        match Eio.Stream.take events with
        | `Resize ->
          Screen.redraw screen;
          wait_for_move game
        | `Key (`Arrow move, _) ->
          show ?last_seen_from:(position game) (Game.step game ~moves:(fun _ -> Some move))
        | `Key (`Escape, []) | `Key (`ASCII 'C', [ `Ctrl ]) -> ()
        | _ -> wait_for_move game
      in
      Fiber.first
        (fun () -> show (Game.start ~rng:(Random.State.make_self_init ()) rules [ id ]))
        (fun () -> Screen.draw screen))
;;
