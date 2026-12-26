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

  let arrow ~dx ~dy =
    match (dx, dy) with
    | 0, -1 -> "↑"
    | 1, -1 -> "↗"
    | 1, 0 -> "→"
    | 1, 1 -> "↘"
    | 0, 1 -> "↓"
    | -1, 1 -> "↙"
    | -1, 0 -> "←"
    | _ -> "↖"
  ;;

  (* What the player should know, in a line. *)
  let describe scene =
    let ({ stage; needed; hint; seconds_left; _ } : View.status) = Scene.status scene in
    let role = (Scene.player scene).role in
    let hint =
      match hint with
      | None -> ""
      | Some (way, dx, dy) ->
        let what =
          match (needed, role) with
          | 0, Human -> "exit"
          | _, Human -> "generator"
          | _, Zombie -> "noise"
        in
        let way =
          match way with
          | Straight -> ""
          | By_stairs_up -> " upstairs"
          | By_stairs_down -> " downstairs"
        in
        Printf.sprintf " %s%s %s |" what way (arrow ~dx ~dy)
    in
    let generators =
      if needed = 1 then "1 generator" else Printf.sprintf "%d generators" needed
    in
    let goal =
      match (needed, role) with
      | 0, _ -> "The exits are open!"
      | _, Human -> generators ^ " to repair"
      | _, Zombie -> "They need " ^ generators
    in
    let shelf =
      let is_shelf (x, y) = Scene.ground scene ~x ~y = Some Shelf in
      if role = Human && List.exists is_shelf [ (0, 0); (0, 1); (1, 0); (0, -1); (-1, 0) ]
      then " SPACE drops the shelf |"
      else ""
    in
    let time = Printf.sprintf "%d:%02d" (seconds_left / 60) (seconds_left mod 60) in
    match stage with
    | Waiting -> "Waiting for other players |"
    | Playing -> Printf.sprintf "%s | %s |%s%s" time goal hint shelf
    | Watching -> Printf.sprintf "%s | You escaped! Someone is still inside |" time
  ;;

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

  let render_text terminal lines =
    let columns, rows = Notty_eio.Term.size terminal in
    let line text = I.hsnap columns (I.string A.empty text) in
    let text = I.vcat (List.map line lines) in
    let above = Int.max 0 ((rows - I.height text) / 2) in
    Notty_eio.Term.image terminal I.(void 0 above <-> text)
  ;;

  let render ~status ~progress terminal scene =
    let columns, rows = Notty_eio.Term.size terminal in
    let status = describe scene ^ " " ^ status in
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

    type shown =
      | Scene of Scene.t
      | Standing of Standing.t

    type t =
      { clock : Eio.Time.Mono.ty r;
        terminal : Notty_eio.Term.t;
        status : string;
        mutable last : (shown * Mtime.t) option;
        (* Only the newest is worth drawing. With when it was received. *)
        latest : (shown * Mtime.t) Latest.t
      }

    let create ~env ~status terminal =
      { clock = Eio.Stdenv.mono_clock env;
        terminal;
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
      let before =
        match t.last with
        | Some (Scene scene, _) -> Some scene
        | Some (Standing _, _) | None -> None
      in
      show t (Scene (Scene.of_view ?before view))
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
      (Scene.status scene).danger = 0
      && List.for_all
           (fun ({ x; y; from_x; from_y; _ } : Scene.character) -> x = from_x && y = from_y)
           (Scene.characters scene)
    ;;

    let rec animate t scene ~elapsed =
      let progress =
        if is_still scene then 1. else Float.min 1. (elapsed () /. move_duration)
      in
      render ~status:t.status ~progress t.terminal scene;
      if progress < 1.
      then (
        Eio.Time.Mono.sleep t.clock frame_duration;
        if Latest.is_empty t.latest then animate t scene ~elapsed)
    ;;

    let show_wait t (standing : Standing.t) ~elapsed =
      let waited = Float.to_int (elapsed ()) in
      render_text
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
       | Scene scene -> animate t scene ~elapsed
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
    | `Key (`ASCII ' ', _) -> Command Drop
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
      and drops = ref false
      and again = Latest.create () in
      let rec handle_keys () =
        match next_key events with
        | Command Quit -> ()
        | Command (Move move) ->
          next_move := Some move;
          handle_keys ()
        | Command Drop ->
          drops := true;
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
          and dropped = !drops in
          next_move := None;
          drops := false;
          let elapsed = float (ticks + 1) *. config.tick_delta in
          play
            ?last_seen_from:position
            ~ticks:(ticks + 1)
            (Game.step game ~moves:(fun _ -> move) ~drops:(fun _ -> dropped) ~elapsed))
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
