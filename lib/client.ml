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

  let render drawing terminal ~status ~news ~plan ~progress ~age ~time scene =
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
    let status = News.status_line ?plan scene ^ " | " ^ status in
    let status =
      if progress < 1. || Picture.is_whole picture scene
      then status
      else "Make the terminal larger to see everything. " ^ status
    in
    Display.text display ~x:0 ~y:row Plain status;
    Option.iter
      (fun news -> Display.centered display ~y:1 news_style ("  " ^ news ^ "  "))
      news;
    Option.iter (Plan.draw display) plan;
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

    let news_duration = Mtime.Span.(News.duration * ms)

    type news =
      { text : string;
        until : Mtime.t
      }

    type shown =
      | Scene of Scene.t * news option
      | Waiting of Waiting.t
      | Standing of Standing.t

    type t =
      { clock : Eio.Time.Mono.ty r;
        terminal : Notty_eio.Term.t;
        drawing : drawing;
        status : string;
        mutable last : (shown * Mtime.t) option;
        mutable board : Board.t;
        (* Of the space bar. *)
        mutable repeats : Repeats.t;
        (* Only the newest is worth drawing. With when it was received. *)
        latest : (shown * Mtime.t) Latest.t
      }

    let create ~env ~status terminal =
      { clock = Eio.Stdenv.mono_clock env;
        terminal;
        drawing = start_drawing ();
        status;
        last = None;
        board = Board.none;
        repeats = Repeats.none;
        latest = Latest.create ()
      }
    ;;

    let seconds time = Mtime.Span.to_float_ns (Mtime.span Mtime.min_stamp time) /. 1e9
    let now t = seconds (Eio.Time.Mono.now t.clock)

    (* What a key does, and what is left of it for the server. *)
    let obey t (command : Protocol.command) =
      let now = now t in
      let opens =
        match t.last with
        | Some (Scene (scene, _), _) -> News.opens_panel scene
        | Some ((Waiting _ | Standing _), _) | None -> true
      in
      let board, command =
        match command with
        | Act ->
          let repeats, press = Repeats.press t.repeats ~now in
          t.repeats <- repeats;
          (match press with
           | `Pressed -> Board.obey ~opens t.board Act ~now
           | `Held since -> Board.hold t.board ~since ~now
           | `Repeated -> (t.board, None))
        | command -> Board.obey t.board command ~now
      in
      t.board <- board;
      command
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
        | Some ((Standing _ | Waiting _), _) | None -> (None, None)
      in
      let scene = Scene.of_view ?before view in
      let panel =
        match (Scene.status scene).task with
        | Panel panel -> Some panel
        | No_task | Breaker _ -> None
      in
      let news = News.between ~board:t.board before scene in
      t.board <- Board.next t.board panel ~now:(seconds now);
      let news =
        match (news, old_news) with
        | Some text, _ ->
          Option.map (fun until -> { text; until }) (Mtime.add_span now news_duration)
        | None, Some { until; _ } when Mtime.is_later now ~than:until -> None
        | None, old_news -> old_news
      in
      show t (Scene (scene, news))
    ;;

    let show_waiting t waiting = show t (Waiting waiting)
    let show_standing t standing = show t (Standing standing)

    let redraw t =
      Option.iter
        (fun ((shown, _) as last) ->
          Latest.put
            t.latest
            (match shown with
             | Scene _ -> (shown, Mtime.min_stamp)
             | Waiting _ | Standing _ -> last))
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
      and time = now t in
      let plan = News.plan scene ~board:t.board ~now:time in
      render t.drawing t.terminal ~status:t.status ~news:text ~plan ~progress ~age ~time scene;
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

    (* Between games there is only text, and maybe seconds that go by. *)
    let show_text t (next : Waiting.t) lines ~elapsed =
      let waited = Float.to_int (elapsed ()) in
      render_text t.drawing t.terminal (lines ~waited @ [ ""; t.status ]);
      if Option.is_some next.starts_in
      then (
        Eio.Time.Mono.sleep t.clock 0.25;
        if Latest.is_empty t.latest then redraw t)
    ;;

    let lines_before_first waiting ~waited =
      [ Waiting.first_game waiting ~waited;
        (if waiting.is_ready
         then "You are ready"
         else if Waiting.can_ask waiting
         then "ENTER to start now"
         else "")
      ]
    ;;

    let lines_after (standing : Standing.t) ~waited =
      let group { Recap.count; word; _ } =
        Printf.sprintf "%d %s" count (String.lowercase_ascii word)
      in
      [ Recap.title standing; String.concat ", " (List.map group (Recap.groups standing)) ]
      @ (* Practice has no points. *)
      (if standing.next.here > 0 then [ ""; Recap.gain standing ] else [])
      @ Option.to_list (Recap.total standing)
      @ [ "";
          Waiting.next_game standing.next ~waited;
          (if standing.next.is_ready then "Waiting for the others" else "ENTER to play again")
        ]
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
       | Waiting waiting -> show_text t waiting (lines_before_first waiting) ~elapsed
       | Standing standing -> show_text t standing.next (lines_after standing) ~elapsed);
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
    | `Key (`Enter, _) -> Command Ready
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
        | Received (Waiting waiting) ->
          Screen.show_waiting screen waiting;
          show_updates ()
        | Received (Update view) ->
          Screen.show_view screen view;
          show_updates ()
        | Received (Game_over standing) ->
          Screen.show_standing screen standing;
          show_updates ()
        | Closed ->
          (match screen.last with
           | Some (Standing _, _) -> Left_out
           | Some ((Scene _ | Waiting _), _) | None -> Disconnected)
        | Broken reason -> Failed reason
      in
      let rec send_commands () =
        match next_key events with
        | Command command ->
          (match Screen.obey screen command with
           | Some Quit -> Quit
           | Some command ->
             Ws.Client.send conn (Protocol.encode_command command);
             send_commands ()
           | None -> send_commands ())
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
    let clock = Eio.Stdenv.mono_clock env in
    with_terminal ~env (fun terminal events ->
      let screen = Screen.create ~env ~status:"Practice, ESC to quit" terminal in
      let practice = Practice.start ~rng:(Random.State.make_self_init ()) rules
      and again = Latest.create () in
      let rec handle_keys () =
        match next_key events with
        | Command command ->
          (match Screen.obey screen command with
           | Some Quit -> ()
           | Some command ->
             Practice.obey practice command;
             Latest.put again ();
             handle_keys ()
           | None -> handle_keys ())
        | Resize ->
          Screen.redraw screen;
          handle_keys ()
      in
      let rec play () =
        match Practice.now practice with
        | Update view ->
          Screen.show_view screen view;
          Eio.Time.Mono.sleep clock config.tick_delta;
          Practice.tick practice;
          play ()
        | Waiting _ -> wait ()
        | Game_over standing ->
          Screen.show_standing screen standing;
          wait ()
      and wait () =
        match Practice.now practice with
        | Update _ -> play ()
        | Waiting _ | Game_over _ ->
          Latest.await again;
          wait ()
      in
      Fiber.any [ handle_keys; play; (fun () -> Screen.draw screen) ])
;;
