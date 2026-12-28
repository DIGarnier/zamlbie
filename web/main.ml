(** The client for browsers: the same game as in a terminal, but drawn as often as the
    screen can. *)

open Js_of_ocaml

open struct
  let window = Dom_html.window

  type session =
    | Online of Remote.Seat.t
    | Alone of Practice.t
    | Learning of Practice.t * Page.choice option  (** With what they wanted to play. *)
    | Nobody_plays of Practice.t  (** Behind the menu, for it to look like the game. *)

  type t =
    { stage : Stage.t;
      canvas : Dom_html.canvasElement Js.t;
      mutable controls : Controls.t option;
      mutable session : session option;
      (* Each one has its own, for what comes too late to be left out. *)
      mutable number : int;
      mutable link : string option;
      mutable scene : Scene.t option;
      mutable standing : (Standing.t * float) option;
      mutable board : Board.t;
      mutable pace : Pace.t;
      quality : Quality.t
    }

  let after seconds f =
    ignore (Dom_html.setTimeout f (1000. *. seconds) : Dom_html.timeout_id_safe)
  ;;

  let show_view t view ~is_played =
    let now = Controls.now () in
    let before = t.scene in
    let scene = Scene.of_view ?before view in
    let is_next =
      Option.fold before ~none:false ~some:(fun before -> Scene.is_next ~before scene)
    in
    t.scene <- Some scene;
    t.standing <- None;
    Stage.show t.stage scene ~is_next ~now ~duration:(Pace.next_view t.pace ~now);
    if is_played
    then (
      let panel =
        match (Scene.status scene).task with
        | Panel panel -> Some panel
        | No_task | Breaker _ -> None
      in
      t.board <- Board.next t.board panel ~now;
      Page.show_status scene ~link:t.link;
      (match t.session with
       | Some (Learning (practice, _)) ->
         Page.show_lesson
           (Practice.lesson practice)
           ~repair:(Page.repair ())
           ~can_act:(Option.is_some (News.action scene))
       | Some (Online _ | Alone _ | Nobody_plays _) | None ->
         Option.iter Page.show_news (News.between before scene));
      Option.iter Controls.next_view t.controls)
  ;;

  let show_event t (event : Protocol.playing Protocol.event) =
    match event with
    | Update view -> show_view t view ~is_played:true
    | Game_over standing ->
      t.scene <- None;
      t.board <- Board.none;
      (match t.session with
       | Some (Learning (_, next)) ->
         Page.Memory.learned ();
         Page.show_learned
           ~escaped:(standing.result.fate = Escaped)
           ~goes_on:(Option.is_some next)
       | Some (Online _ | Alone _ | Nobody_plays _) | None ->
         t.standing <- Some (standing, Controls.now ());
         Page.show_recap standing ~waited:0)
  ;;

  let start t session ~link ~tick =
    t.number <- t.number + 1;
    t.session <- Some session;
    t.link <- link;
    t.scene <- None;
    t.standing <- None;
    t.board <- Board.none;
    t.pace <- Pace.create ~tick;
    Stage.hide t.stage;
    let is_played =
      match session with
      | Online _ | Alone _ | Learning _ -> true
      | Nobody_plays _ -> false
    in
    if is_played then Page.show_game ();
    Option.iter (Controls.turn ~on:is_played) t.controls
  ;;

  (* Makes time go by for a game without a server. *)
  let rec keep_going t practice ~number ~tick ~next ~show =
    let now = Controls.now () in
    let next = Float.max now (next +. tick) in
    after (next -. now) (fun () ->
      if t.number = number
      then (
        (match Practice.now practice with
         | Update _ ->
           Practice.tick practice;
           show (Practice.now practice)
         | Game_over _ -> ());
        keep_going t practice ~number ~tick ~next ~show))
  ;;

  let step : Game.move -> int * int = function
    | `Up -> (0, -1)
    | `Down -> (0, 1)
    | `Left -> (-1, 0)
    | `Right -> (1, 0)
  ;;

  (* Someone who goes straight ahead behind the menu, and turns when they have to, or for no
     reason. *)
  let wander scene ~last =
    let is_free move =
      let x, y = step move in
      match Scene.ground scene ~x ~y with
      | Some (Floor | Shelf) -> true
      | Some _ | None -> false
    in
    match List.filter is_free [ `Up; `Down; `Left; `Right ] with
    | [] -> last
    | _ when is_free last && Random.int 6 > 0 -> last
    | free -> List.nth free (Random.int (List.length free))
  ;;

  let start_practice t ~is_played =
    let config = { Rules.default_config with repair = Page.repair () } in
    match Rules.validate config with
    | Error reason -> failwith reason
    | Ok rules ->
      let practice = Practice.start ~rng:(Random.State.make_self_init ()) rules
      and tick = config.tick_delta in
      start t (if is_played then Alone practice else Nobody_plays practice) ~link:None ~tick;
      let going = ref `Right in
      let show (event : _ Protocol.event) =
        match event with
        | _ when is_played -> show_event t event
        | Update view ->
          show_view t view ~is_played:false;
          Option.iter
            (fun scene ->
              going := wander scene ~last:!going;
              Practice.obey practice (Move !going))
            t.scene
        | Game_over _ -> Practice.obey practice Play_again
      in
      show (Practice.now practice);
      keep_going t practice ~number:t.number ~tick ~next:(Controls.now ()) ~show
  ;;

  let start_lesson t ~next =
    let practice = Practice.start_lesson (Page.repair ())
    and tick = Rules.default_config.tick_delta in
    start t (Learning (practice, next)) ~link:None ~tick;
    let show = show_event t in
    show (Practice.now practice);
    keep_going t practice ~number:t.number ~tick ~next:(Controls.now ()) ~show
  ;;

  (* Free hosts stop servers that nobody uses. *)
  let waking_up = "Waking up the server. This can take a minute…"

  let rec go_home ?notice t =
    (match t.session with
     | Some (Online seat) -> Remote.Seat.leave seat
     (* They have seen enough of it. *)
     | Some (Learning _) -> Page.Memory.learned ()
     | Some (Alone _ | Nobody_plays _) | None -> ());
    Page.forget_link ();
    start_practice t ~is_played:false;
    Page.show_home ?notice ();
    list_games t ~number:t.number

  and list_games t ~number =
    if t.number = number
    then (
      let is_answered = ref false in
      Remote.list_lobbies (fun answer ->
        is_answered := true;
        if t.number = number
        then (
          (match answer with
           | Ok lobbies -> Page.show_lobbies lobbies (choose t)
           | Error reason -> Page.show_no_lobbies reason);
          after 2. (fun () -> list_games t ~number)));
      after 3. (fun () ->
        if t.number = number && not !is_answered then Page.show_no_lobbies waking_up))

  and join t game =
    let number = t.number + 1 in
    let is_there () = t.number = number in
    let seat =
      Remote.Seat.join
        game
        ~on_event:(fun event -> if is_there () then show_event t event)
        ~on_end:(fun ending ->
          if is_there ()
          then
            go_home
              t
              ~notice:
                (match ending with
                 | Refused reason | Lost reason -> reason
                 | Left_out -> "The others went on without you, or nobody played for too long."))
    in
    let tick = Rules.default_config.tick_delta in
    start t (Online seat) ~link:(Some (Page.link_to game)) ~tick;
    after 3. (fun () ->
      if is_there () && Option.is_none t.scene && Option.is_none t.standing
      then Page.show_news waking_up)

  (* Nobody plays without having seen the lesson, or skipped it. *)
  and choose t choice =
    if Page.Memory.has_learned () then play t choice else start_lesson t ~next:(Some choice)

  and go_on t =
    match t.session with
    | Some (Learning (_, next)) ->
      Page.Memory.learned ();
      Option.fold next ~none:(fun () -> go_home t) ~some:(fun choice () -> play t choice) ()
    | Some (Online _ | Alone _ | Nobody_plays _) | None -> ()

  and play t : Page.choice -> unit = function
    | Practise -> start_practice t ~is_played:true
    | Join game -> join t game
    | Create config ->
      let number = t.number in
      Remote.create_game config (fun answer ->
        if t.number = number
        then (
          match answer with
          | Ok game -> join t game
          | Error reason -> Page.show_home ~notice:reason ()))
  ;;

  let learn t =
    let next =
      match t.session with
      | Some (Learning (_, next)) -> next
      | Some (Online _ | Alone _ | Nobody_plays _) | None -> None
    in
    start_lesson t ~next
  ;;

  let obey t (command : Protocol.command) =
    match (command, t.session) with
    | Play_again, Some (Learning _) -> if Option.is_none t.scene then go_on t
    | Quit, _ -> go_home t
    | command, Some (Online seat) -> Remote.Seat.send seat command
    | command, Some (Alone practice | Learning (practice, _)) ->
      Practice.obey practice command;
      (match (command, t.standing) with
       | Play_again, Some _ -> show_event t (Practice.now practice)
       | _ -> ())
    | _, (Some (Nobody_plays _) | None) -> ()
  ;;

  let change t f =
    let board, command = f ~now:(Controls.now ()) in
    t.board <- board;
    Option.iter (obey t) command
  ;;

  let press t command = change t (Board.obey t.board command)

  let touch t cell =
    Option.iter
      (fun (board, command) ->
        t.board <- board;
        obey t command)
      (Board.press t.board cell ~now:(Controls.now ()))
  ;;

  (* The button is for fingers: they only need it to get in and out. *)
  let act t = press t (if Board.is_open t.board then Quit else Act)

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

  let rec draw_frames t =
    let draw now =
      (* All that is drawn is for this moment, whenever it is computed. *)
      let now = Js.to_float now /. 1000. in
      if Quality.measure t.quality ~now then resize t;
      Stage.draw t.stage ~now ~leans:(leans t);
      Page.show_plan
        (match (t.scene, t.session) with
         | Some scene, Some (Online _ | Alone _ | Learning _) ->
           News.plan scene ~board:t.board ~now
         | _ -> None);
      draw_frames t
    in
    ignore
      (window##requestAnimationFrame (Js.wrap_callback draw)
       : Dom_html.animation_frame_request_id)
  ;;

  (* Someone waits for the last ones: it takes fewer and fewer seconds. *)
  let rec count_down t =
    Option.iter
      (fun ((standing : Standing.t), since) ->
        if Option.is_some standing.starts_in
        then
          Page.show_recap standing ~waited:(Float.to_int (Controls.now () -. since)))
      t.standing;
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
          scene = None; standing = None; board = Board.none; pace = Pace.create ~tick:Rules.default_config.tick_delta;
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
      Page.on_play_again (fun () -> obey t Play_again);
      Page.on_act (fun () -> act t);
      Page.on_plan ~pull:(fun () -> press t Act) ~press:(touch t);
      Page.on_lesson ~learn:(fun () -> learn t) ~go_on:(fun () -> go_on t);
      Page.on_copy ();
      window##.onresize
      := Dom_html.handler (fun _ ->
        resize t;
        Js._true);
      resize t;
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
