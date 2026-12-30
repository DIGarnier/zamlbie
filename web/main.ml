(** The client for browsers: the same game as in a terminal, but drawn as often as the
    screen can. *)

open Js_of_ocaml

open struct
  let window = Dom_html.window

  type session =
    | Looking  (** For a game to join. *)
    | Online of Remote.Seat.t
    | Alone of Practice.t
    | Learning of Practice.t * Page.choice option  (** With what they wanted to play. *)

  type t =
    { stage : Stage.t;
      canvas : Dom_html.canvasElement Js.t;
      mutable controls : Controls.t option;
      mutable session : session option;
      (* Each one has its own, for what comes too late to be left out. *)
      mutable number : int;
      mutable link : string option;
      mutable scene : Scene.t option;
      (* What they wait for when there is no scene, and since when. *)
      mutable waits : ([ `Before_first of Waiting.t | `After of Standing.t ] * float) option;
      mutable board : Board.t;
      mutable pace : Pace.t;
      quality : Quality.t
    }

  let after seconds f =
    ignore (Dom_html.setTimeout f (1000. *. seconds) : Dom_html.timeout_id_safe)
  ;;

  let resize t =
    let ratio = Js.to_float window##.devicePixelRatio *. Quality.scale t.quality in
    let size length = Int.max 1 (Float.to_int (Float.round (float length *. ratio))) in
    let width = size t.canvas##.clientWidth
    and height = size t.canvas##.clientHeight in
    if width <> t.canvas##.width || height <> t.canvas##.height
    then (
      t.canvas##.width := width;
      t.canvas##.height := height)
  ;;

  let show_view t view =
    let now = Controls.now () in
    let before = t.scene in
    let scene = Scene.of_view ?before view in
    let is_next =
      Option.fold before ~none:false ~some:(fun before -> Scene.is_next ~before scene)
    in
    if Option.is_none before then Page.show_game ();
    t.scene <- Some scene;
    t.waits <- None;
    Stage.show t.stage scene ~is_next ~now ~duration:(Pace.next_view t.pace ~now);
    let panel =
      match (Scene.status scene).task with
      | Panel panel -> Some panel
      | No_task | Breaker _ -> None
    in
    let news = News.between ~board:t.board before scene in
    t.board <- Board.next t.board panel ~now;
    Page.show_status scene;
    (match t.session with
     | Some (Learning (practice, _)) ->
       Page.show_lesson
         (Practice.lesson practice)
         ~repair:Rules.default_config.repair
         ~can_act:(Option.is_some (News.action scene))
         ~is_open:(Board.is_open t.board)
     | Some (Looking | Online _ | Alone _) | None ->
       Option.iter Page.show_news news);
    Option.iter Controls.next_view t.controls
  ;;

  let wait t what =
    t.scene <- None;
    t.board <- Board.none;
    Stage.hide t.stage;
    t.waits <- Some (what, Controls.now ())
  ;;

  let show_event t (event : Protocol.playing Protocol.event) =
    match event with
    | Update view -> show_view t view
    | Waiting waiting ->
      wait t (`Before_first waiting);
      Page.show_waiting (Some waiting) ~link:t.link
    | Game_over standing ->
      wait t (`After standing);
      (match t.session with
       | Some (Learning (_, next)) ->
         Page.Memory.learned ();
         Page.show_learned
           ~escaped:(standing.result.fate = Escaped)
           ~goes_on:(Option.is_some next)
       | Some (Looking | Online _ | Alone _) | None -> Page.show_recap standing)
  ;;

  let start t session ~link ~tick =
    t.number <- t.number + 1;
    t.session <- session;
    t.link <- link;
    t.scene <- None;
    t.waits <- None;
    t.board <- Board.none;
    t.pace <- Pace.create ~tick;
    Stage.hide t.stage;
    let is_away = Option.is_some session in
    (if is_away then Device.Way_back.open_ else Device.Way_back.close) ();
    Device.Screen.stay_on is_away;
    Option.iter (Controls.turn ~on:is_away) t.controls
  ;;

  (* Makes time go by for a game without a server. *)
  let rec keep_going t practice ~number ~tick ~next =
    let now = Controls.now () in
    let next = Float.max now (next +. tick) in
    after (next -. now) (fun () ->
      if t.number = number
      then (
        (match Practice.now practice with
         | Update _ ->
           Practice.tick practice;
           show_event t (Practice.now practice)
         | Waiting _ | Game_over _ -> ());
        keep_going t practice ~number ~tick ~next))
  ;;

  let step : Game.move -> int * int = function
    | `Up -> (0, -1)
    | `Down -> (0, 1)
    | `Left -> (-1, 0)
    | `Right -> (1, 0)
  ;;

  let start_alone t practice session =
    let tick = Rules.default_config.tick_delta in
    start t (Some session) ~link:None ~tick;
    show_event t (Practice.now practice);
    keep_going t practice ~number:t.number ~tick ~next:(Controls.now ())
  ;;

  let start_practice t =
    match Rules.validate Rules.default_config with
    | Error reason -> failwith reason
    | Ok rules ->
      let practice = Practice.start ~rng:(Random.State.make_self_init ()) rules in
      start_alone t practice (Alone practice)
  ;;

  let start_lesson t ~next =
    let practice = Practice.start_lesson Rules.default_config.repair in
    start_alone t practice (Learning (practice, next))
  ;;

  (* Free hosts stop servers that nobody uses. *)
  let waking_up = "Waking up the server. This can take a minute…"

  let tick = Rules.default_config.tick_delta

  (* There is something to wait for if [is_done] is still false after a while. *)
  let explain_delay t ~is_done explain =
    let number = t.number in
    after 3. (fun () -> if t.number = number && not (is_done ()) then explain ())
  ;;

  (* The one that is about to start, as far as anyone can tell. *)
  let best_lobby (lobbies : Game_t.lobby_info list) =
    List.fold_left
      (fun best (lobby : Game_t.lobby_info) ->
        match best with
        | Some (best : Game_t.lobby_info) when best.current_players >= lobby.current_players ->
          Some best
        | Some _ | None -> Some lobby)
      None
      lobbies
  ;;

  let rec go_home ?notice t =
    (match t.session with
     | Some (Online seat) -> Remote.Seat.leave seat
     (* They have seen enough of it. *)
     | Some (Learning _) -> Page.Memory.learned ()
     | Some (Looking | Alone _) | None -> ());
    start t None ~link:None ~tick;
    Page.show_home ?notice ();
    look_at_lobbies t ~number:t.number ~notice:(Option.value notice ~default:"")

  (* The notice that they come home with stays until there is a more pressing one. *)
  and look_at_lobbies t ~number ~notice =
    if t.number = number
    then (
      let is_answered = ref false in
      Remote.list_lobbies (fun answer ->
        is_answered := true;
        if t.number = number
        then (
          (match answer with
           | Ok lobbies ->
             Page.show_notice notice;
             Page.show_waiting_players
               (Option.fold (best_lobby lobbies) ~none:0 ~some:(fun lobby ->
                  lobby.Game_t.current_players))
           | Error reason ->
             Page.show_notice reason;
             Page.show_waiting_players 0);
          after 2. (fun () -> look_at_lobbies t ~number ~notice)));
      explain_delay t ~is_done:(fun () -> !is_answered) (fun () -> Page.show_notice waking_up))
  ;;

  let look t ~text =
    start t (Some Looking) ~link:None ~tick;
    Page.show_waiting None ~text ~link:None;
    explain_delay
      t
      ~is_done:(fun () -> Option.is_some t.scene || Option.is_some t.waits)
      (fun () -> Page.show_waiting None ~text:waking_up ~link:None)
  ;;

  (* [if_refused] is told why the player couldn't get in. *)
  let join t game ~if_refused =
    look t ~text:"Joining…";
    let number = t.number in
    let is_there () = t.number = number in
    let seat =
      Remote.Seat.join
        game
        ~on_event:(fun event -> if is_there () then show_event t event)
        ~on_end:(fun ending ->
          if is_there ()
          then (
            match ending with
            | Refused reason -> if_refused reason
            | Lost reason -> go_home t ~notice:reason
            | Left_out ->
              go_home t ~notice:"The others went on without you, or nobody played for too long."))
    in
    t.session <- Some (Online seat);
    t.link <- Some (Page.link_to game)
  ;;

  let create t config =
    look t ~text:"Opening a game…";
    let number = t.number in
    Remote.create_game config (fun answer ->
      if t.number = number
      then (
        match answer with
        | Ok game -> join t game ~if_refused:(fun reason -> go_home t ~notice:reason)
        | Error reason -> go_home t ~notice:reason))
  ;;

  (* With others if there are any, or else in a new game for them to find. *)
  let play_with_anyone t =
    look t ~text:"Looking for a game…";
    let number = t.number in
    let create _ = create t { Rules.default_config with max_player_count = 4 } in
    Remote.list_lobbies (fun answer ->
      if t.number = number
      then (
        match Result.map best_lobby answer with
        (* It may have started since. *)
        | Ok (Some { game_id; _ }) -> join t game_id ~if_refused:create
        | Ok None -> create ()
        | Error reason -> go_home t ~notice:reason))
  ;;

  let play t : Page.choice -> unit = function
    | Play -> play_with_anyone t
    | Practise -> start_practice t
    | Join game -> join t game ~if_refused:(fun reason -> go_home t ~notice:reason)
    | Create config -> create t config
  ;;

  (* Nobody plays without having seen the lesson, or skipped it. *)
  let choose t choice =
    if Page.Memory.has_learned () then play t choice else start_lesson t ~next:(Some choice)
  ;;

  let go_on t =
    match t.session with
    | Some (Learning (_, next)) ->
      Page.Memory.learned ();
      Option.fold next ~none:(fun () -> go_home t) ~some:(fun choice () -> play t choice) ()
    | Some (Looking | Online _ | Alone _) | None -> ()
  ;;

  let learn t =
    let next =
      match t.session with
      | Some (Learning (_, next)) -> next
      | Some (Looking | Online _ | Alone _) | None -> None
    in
    start_lesson t ~next
  ;;

  let obey t (command : Protocol.command) =
    match (command, t.session) with
    | Ready, Some (Learning _) -> if Option.is_none t.scene then go_on t
    | Quit, _ -> go_home t
    | command, Some (Online seat) -> Remote.Seat.send seat command
    | command, Some (Alone practice | Learning (practice, _)) ->
      Practice.obey practice command;
      (match (command, t.waits) with
       | Ready, Some _ -> show_event t (Practice.now practice)
       | _ -> ())
    | _, (Some Looking | None) -> ()
  ;;

  let change t f =
    let board, command = f ~now:(Controls.now ()) in
    t.board <- board;
    Option.iter (obey t) command
  ;;

  let press t command =
    let opens = Option.fold t.scene ~none:true ~some:News.opens_panel in
    change t (Board.obey ~opens t.board command)
  ;;

  let touch t cell =
    Option.iter
      (fun (board, command) ->
        t.board <- board;
        obey t command)
      (Board.press t.board cell ~now:(Controls.now ()))
  ;;

  (* The button is for fingers: they only need it to get in and out. *)
  let act t = press t (if Board.is_open t.board then Quit else Act)

  (* Even from inside a panel. *)
  let throw t =
    if Board.is_open t.board then press t Quit;
    obey t Act
  ;;

  (* Players lean where they are about to go, as the server only moves them once in a while:
     they see at once that they were heard. *)
  let leans t =
    let still = #(0., 0.) in
    match (t.scene, Option.bind t.controls Controls.goes) with
    | Some scene, Some move when (Scene.status scene).stage = Playing ->
      let x, y = step move in
      let far = if Tile.is_solid (Scene.ground scene ~x ~y) then 0.07 else 0.16 in
      #(far *. float x, 1.4 *. far *. float y)
    | _ -> still
  ;;

  let rec draw_frames t =
    let draw now =
      (* All that is drawn is for this moment, whenever it is computed. *)
      let now = Js.to_float now /. 1000. in
      if Option.is_some t.scene
      then (
        let (_ : bool) = Quality.measure t.quality ~now in
        (* Not when the size changes, but right before it is drawn again: in between, there
           would be nothing on the screen. *)
        resize t;
        Stage.draw t.stage ~now ~leans:(leans t));
      Page.show_plan (Option.bind t.scene (News.plan ~board:t.board ~now));
      draw_frames t
    in
    ignore
      (window##requestAnimationFrame (Js.wrap_callback draw)
       : Dom_html.animation_frame_request_id)
  ;;

  (* Someone waits for the last ones: it takes fewer and fewer seconds. *)
  let rec count_down t =
    Option.iter
      (fun (what, since) ->
        Page.count_down what ~waited:(Float.to_int (Controls.now () -. since)))
      t.waits;
    after 0.5 (fun () -> count_down t)
  ;;

  let start_page () =
    let canvas = Page.screen () in
    match Stage.create canvas with
    | None ->
      Page.show_failure "This browser can't draw the game: it needs WebGL 2."
    | Some stage ->
      let t =
        { stage; canvas; controls = None; session = None; number = 0; link = None;
          scene = None; waits = None; board = Board.none; pace = Pace.create ~tick;
          quality = Quality.create () }
      in
      let controls =
        Controls.create
          ~screen:(canvas :> Dom_html.element Js.t)
          ~joystick:(Page.joystick ())
          ~send:(press t)
          ~hold:(fun ~since -> change t (Board.hold t.board ~since))
          ~is_inside:(fun () -> Board.is_open t.board)
      in
      t.controls <- Some controls;
      Page.on_choice (choose t);
      Page.on_leave (fun () -> go_home t);
      Page.on_ready (fun () -> obey t Ready);
      Page.on_act (fun () -> act t);
      Page.on_throw (fun () -> throw t);
      Page.on_plan ~pull:(fun () -> press t Act) ~press:(touch t);
      Page.on_lesson ~learn:(fun () -> learn t) ~go_on:(fun () -> go_on t);
      Page.on_copy ();
      Device.behave_like_a_game ();
      Device.Way_back.on_back (fun () -> go_home t);
      let follow_link () =
        match Page.linked_game () with
        | Some game -> choose t (Join game)
        | None -> ()
      in
      Remote.find (fun () ->
        Page.on_new_link follow_link;
        match Page.linked_game () with
        | Some _ -> follow_link ()
        | None -> go_home t);
      count_down t;
      draw_frames t
  ;;
end

let () =
  Random.self_init ();
  try start_page () with
  | Failure reason ->
    Page.show_failure "The game could not start.";
    Console.console##error (Js.string reason)
;;
