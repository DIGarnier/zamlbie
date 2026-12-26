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
  (* Why this client stopped playing. *)
  type outcome =
    | Quit
    | Left_out  (** The others play without them, or nobody did for long. *)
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

  (* What the player should know, in a line. *)

  let count n what = Printf.sprintf "%d %s%s" n what (if n = 1 then "" else "s")

  let explain_result ({ fate; escaped; infected; left_behind; catches } : Game.result) =
    let caught = infected + left_behind in
    let you =
      match fate with
      | Escaped -> "You escaped!"
      | Infected -> "You were infected."
      | Left_behind -> "The time is up, and you are still inside."
      | First_zombie when escaped = 0 -> "Nobody got away from you!"
      | First_zombie when caught = 0 -> "They all got away."
      | First_zombie -> "Some got away from you."
    in
    [ you;
      Printf.sprintf "%d escaped, %d infected, %d left behind." escaped infected left_behind
    ]
    @ if catches > 0 then [ "You caught " ^ count catches "human" ^ "." ] else []
  ;;

  let explain_score ({ result; round; points; best; _ } : Standing.t) =
    Printf.sprintf
      "Game %d: %s for you. %s"
      round
      (count (Game.points result) "point")
      (if points = 0 && best = 0
       then "Nobody has any yet."
       else if points = best
       then Printf.sprintf "You have %d, the best score!" points
       else Printf.sprintf "You have %d, and the best has %d." points best)
  ;;

  (* [waited] is for how many seconds they have seen this. *)
  let explain_wait ({ here; ready; is_ready; starts_in; _ } : Standing.t) ~waited =
    let others =
      if here = 0
      then "This was only practice."
      else if here = 1
      then "Everyone else left. Others can still join this game."
      else (
        let start =
          match starts_in with
          | None -> ""
          | Some seconds -> Printf.sprintf ", starting in %d s" (Int.max 0 (seconds - waited))
        in
        Printf.sprintf "%d of %d want to play again%s." ready here start)
    in
    [ others; (if is_ready then "Waiting for the others" else "ENTER to play again") ]
  ;;

  (* What is drawn over and over, without taking more memory. *)
  type drawing =
    { picture : Picture.t;
      display : Display.t
    }

  let start_drawing () = { picture = Picture.create (); display = Display.create () }

  let clear { display; _ } terminal =
    let columns, rows = Notty_eio.Term.size terminal in
    Display.clear display ~columns ~rows
  ;;

  let render_text ({ display; _ } as drawing) terminal lines =
    clear drawing terminal;
    let above = Int.max 0 ((Display.rows display - List.length lines) / 2) in
    List.iteri (fun i line -> Display.centered display ~y:(above + i) Plain line) lines;
    Notty_eio.Term.show terminal display
  ;;

  let news_style =
    Display.Bold
      { ink = Color.rgb ~r:24 ~g:18 ~b:0; paper = Color.rgb ~r:250 ~g:206 ~b:70 }
  ;;

  let render drawing terminal ~status ~news ~progress ~age ~time scene =
    let { picture; display } = drawing in
    clear drawing terminal;
    (* The last row is for the status. *)
    let row = Display.rows display - 1 in
    Picture.draw
      picture
      ~progress
      ~age
      ~time
      scene
      ~columns:(Display.columns display)
      ~height:(2 * row);
    Picture.show picture display;
    let status = News.status_line scene ^ " | " ^ status in
    let status =
      if progress < 1. || Picture.is_whole picture scene
      then status
      else "Make the terminal larger to see everything. " ^ status
    in
    Display.text display ~x:0 ~y:row Plain status;
    Option.iter
      (fun news -> Display.centered display ~y:1 news_style ("  " ^ news ^ "  "))
      news;
    (* Nothing is sent if it looks the same as before. *)
    Notty_eio.Term.show terminal display
  ;;

  (* Shows the views it is given. Moves are short enough to be over before most ticks: what
     is on the screen must not be late. *)
  module Screen = struct
    let move_duration = 0.2
    let frame_duration = 1. /. 30.

    (* When only the lights can change. *)
    let slow_frame_duration = 1. /. 15.

    let news_duration = Mtime.Span.(4 * s)

    type news =
      { text : string;
        until : Mtime.t
      }

    type shown =
      | Scene of Scene.t * news option
      | Standing of Standing.t

    type t =
      { clock : Eio.Time.Mono.ty r;
        terminal : Notty_eio.Term.t;
        drawing : drawing;
        status : string;
        mutable last : (shown * Mtime.t) option;
        (* Only the newest is worth drawing. With when it was received. *)
        latest : (shown * Mtime.t) Latest.t
      }

    let create ~env ~status terminal =
      { clock = Eio.Stdenv.mono_clock env;
        terminal;
        drawing = start_drawing ();
        status;
        last = None;
        latest = Latest.create ()
      }
    ;;

    let show t shown =
      let shown = (shown, Eio.Time.Mono.now t.clock) in
      t.last <- Some shown;
      Latest.put t.latest shown
    ;;

    let show_view t view =
      let now = Eio.Time.Mono.now t.clock in
      let before, old_news =
        match t.last with
        | Some (Scene (scene, news), _) -> (Some scene, news)
        | Some (Standing _, _) | None -> (None, None)
      in
      let scene = Scene.of_view ?before view in
      let news =
        match (News.between before scene, old_news) with
        | Some text, _ ->
          Option.map (fun until -> { text; until }) (Mtime.add_span now news_duration)
        | None, Some { until; _ } when Mtime.is_later now ~than:until -> None
        | None, old_news -> old_news
      in
      show t (Scene (scene, news))
    ;;

    let show_standing t standing = show t (Standing standing)

    let redraw t =
      Option.iter
        (fun ((shown, _) as last) ->
          Latest.put
            t.latest
            (match shown with
             | Scene _ -> (shown, Mtime.min_stamp)
             | Standing _ -> last))
        t.last
    ;;

    let is_still scene =
      List.for_all
        (fun ({ x; y; from_x; from_y; _ } : Scene.character) -> x = from_x && y = from_y)
        (Scene.characters scene)
    ;;

    (* Until there is something else to show. *)
    let rec animate t scene ~(news : news option) ~elapsed =
      let progress =
        if is_still scene then 1. else Float.min 1. (elapsed () /. move_duration)
      in
      let text = Option.map (fun { text; _ } -> text) news in
      let age = elapsed ()
      and time =
        let now = Eio.Time.Mono.now t.clock in
        Mtime.Span.to_float_ns (Mtime.span Mtime.min_stamp now) /. 1e9
      in
      render t.drawing t.terminal ~status:t.status ~news:text ~progress ~age ~time scene;
      let glows =
        Option.is_some (Scene.scent scene)
        || (Scene.status scene).danger > 0
        || (age < Glow.fades
            && (Option.is_some (Scene.scent_before scene) || Scene.danger_before scene > 0))
      in
      let duration =
        if progress < 1. || glows then frame_duration else slow_frame_duration
      in
      Eio.Fiber.first
        (fun () -> Eio.Time.Mono.sleep t.clock duration)
        (fun () -> Latest.wait t.latest);
      if Latest.is_empty t.latest then animate t scene ~news ~elapsed
    ;;

    let show_wait t (standing : Standing.t) ~elapsed =
      let waited = Float.to_int (elapsed ()) in
      render_text
        t.drawing
        t.terminal
        (explain_result standing.result
         @ [ ""; explain_score standing; "" ]
         @ explain_wait standing ~waited
         @ [ ""; t.status ])
    ;;

    (* Never returns. *)
    let rec draw t =
      let shown, start = Latest.await t.latest in
      let elapsed () =
        let elapsed = Mtime.span start (Eio.Time.Mono.now t.clock) in
        Mtime.Span.to_float_ns elapsed /. 1e9
      in
      (match shown with
       | Scene (scene, news) -> animate t scene ~news ~elapsed
       | Standing ({ starts_in = None; _ } as standing) -> show_wait t standing ~elapsed
       | Standing ({ starts_in = Some _; _ } as standing) ->
         show_wait t standing ~elapsed;
         Eio.Time.Mono.sleep t.clock 0.25;
         if Latest.is_empty t.latest then redraw t);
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

  type key =
    | Command of Protocol.command
    | Resize

  let rec next_key events =
    match Eio.Stream.take events with
    | `Key (`Arrow move, _) -> Command (Move move)
    | `Key (`ASCII ' ', _) -> Command Act
    | `Key (`Enter, _) -> Command Play_again
    | `Key (`Escape, []) | `Key (`ASCII 'C', [ `Ctrl ]) -> Command Quit
    | `Resize -> Resize
    | _ -> next_key events
  ;;

  (* One fiber renders whatever the server sends, the other forwards key presses.
     The first to finish decides the outcome. *)
  let play ~env ~game_id conn =
    let status = Printf.sprintf "Game %d, ESC to quit" game_id in
    with_terminal ~env (fun terminal events ->
      let screen = Screen.create ~env ~status terminal in
      let rec show_updates () =
        match receive conn Protocol.Playing with
        | Received (Update view) ->
          Screen.show_view screen view;
          show_updates ()
        | Received (Game_over standing) ->
          Screen.show_standing screen standing;
          show_updates ()
        | Closed ->
          (match screen.last with
           | Some (Standing _, _) -> Left_out
           | Some (Scene _, _) | None -> Disconnected)
        | Broken reason -> Failed reason
      in
      let rec send_commands () =
        match next_key events with
        | Command Quit -> Quit
        | Command command ->
          Ws.Client.send conn (Protocol.encode_command command);
          send_commands ()
        | Resize ->
          Screen.redraw screen;
          send_commands ()
      in
      let clock = Eio.Stdenv.mono_clock env in
      let rec watch_server () =
        Eio.Time.Mono.sleep clock 10.;
        if Ws.Client.check_alive conn then watch_server () else Disconnected
      in
      Fiber.any [ show_updates; send_commands; (fun () -> Screen.draw screen); watch_server ])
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
      | Quit -> ()
      | Left_out -> print_endline "The others went on without you, or nobody played for too long."
      | Disconnected -> failwith "disconnected from server"
      | Failed reason -> failwith ("the server sent something wrong: " ^ reason)));
  Ws.Client.close conn
;;

let offline_game ~env config =
  match Rules.validate config with
  | Error reason -> failwith ("invalid game settings: " ^ reason)
  | Ok rules ->
    let id = 0 in
    let rng = Random.State.make_self_init () in
    let canvas = Game.canvas () in
    let clock = Eio.Stdenv.mono_clock env in
    with_terminal ~env (fun terminal events ->
      let screen = Screen.create ~env ~status:"Practice, ESC to quit" terminal in
      let next_move = ref None
      and acts = ref false
      and again = Latest.create () in
      let rec handle_keys () =
        match next_key events with
        | Command Quit -> ()
        | Command (Move move) ->
          next_move := Some move;
          handle_keys ()
        | Command Act ->
          acts := true;
          handle_keys ()
        | Command Play_again ->
          Latest.put again ();
          handle_keys ()
        | Resize ->
          Screen.redraw screen;
          handle_keys ()
      in
      let rec play ?last_seen_from ~ticks (game : Game.t) =
        Option.iter (Screen.show_view screen) (Game.view ?last_seen_from game canvas id);
        if Game.is_over game
        then Game.result game id
        else (
          let position =
            List.find_map
              (fun ({ id = id'; pos; _ } : Game.player) ->
                if id' = id then Some pos else None)
              game.players
          in
          Eio.Time.Mono.sleep clock config.tick_delta;
          let move = !next_move
          and acted = !acts in
          next_move := None;
          acts := false;
          let elapsed = float (ticks + 1) *. config.tick_delta in
          play
            ?last_seen_from:position
            ~ticks:(ticks + 1)
            (Game.step game ~moves:(fun _ -> move) ~acts:(fun _ -> acted) ~elapsed))
      in
      let rec practise ~round ~points =
        let result = play ~ticks:0 (Game.start ~rng rules [ id ]) in
        let points = points + Game.points result in
        let ready = 0
        and is_ready = false in
        Screen.show_standing
          screen
          { result; round; points; best = points; here = 0; ready; is_ready; starts_in = None };
        if not (Latest.is_empty again) then Latest.await again;
        Latest.await again;
        practise ~round:(round + 1) ~points
      in
      Fiber.any
        [ handle_keys;
          (fun () -> practise ~round:1 ~points:0);
          (fun () -> Screen.draw screen)
        ])
;;
