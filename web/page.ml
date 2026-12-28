(** What is written on the page, over the game. The page itself is in index.html. *)

open Js_of_ocaml

open struct
  let find id = Dom_html.getElementById_exn id
  let show element = element##removeAttribute (Js.string "hidden")
  let hide element = element##setAttribute (Js.string "hidden") (Js.string "")

  (* The browser has to place everything again when something changes: not for nothing. *)
  let write (element : Dom_html.element Js.t) text =
    if Js.to_string (Js.Opt.get element##.textContent (fun () -> Js.string "")) <> text
    then element##.textContent := Js.some (Js.string text)
  ;;

  let add_class (element : Dom_html.element Js.t) name =
    element##.classList##add (Js.string name)
  ;;

  let remove_class (element : Dom_html.element Js.t) name =
    element##.classList##remove (Js.string name)
  ;;

  let add_child tag (parent : Dom_html.element Js.t) text =
    let child = Dom_html.document##createElement (Js.string tag) in
    child##.textContent := Js.some (Js.string text);
    Dom.appendChild parent child;
    child
  ;;

  (* The colour of the tape says what it is about. *)
  let tape : News.tone -> string = function
    | Plain -> "tape"
    | Danger -> "tape red"
    | Way_out -> "tape green"
    | Notice -> "tape yellow"
  ;;

  let set_tape (element : Dom_html.element Js.t) tone =
    let look = Js.string (tape tone) in
    if element##.className <> look then element##.className := look
  ;;

  (* A strip for each line of it, however wide the page is. *)
  let add_lines ?(look = "lines") ?(tone = News.Plain) parent text =
    let line = add_child "p" parent "" in
    line##.className := Js.string look;
    set_tape (add_child "span" line text) tone
  ;;

  let on_click (element : Dom_html.element Js.t) f =
    element##.onclick
    := Dom_html.handler (fun _ ->
      f ();
      (* Or else the space bar would click it again. *)
      element##blur;
      Js._true)
  ;;

  (* Those who play with fingers have no space bar. *)
  let has_fingers () =
    Js.to_bool (Dom_html.window##matchMedia (Js.string "(pointer: coarse)"))##.matches
  ;;

  let value id =
    match Dom_html.CoerceTo.select (find id) |> Js.Opt.to_option with
    | Some select -> Js.to_string select##.value
    | None -> ""
  ;;
end

type choice =
  | Join of int
  | Create of Game_t.config
  | Practise

let screen () =
  Js.Opt.get (Dom_html.CoerceTo.canvas (find "screen")) (fun () -> failwith "no canvas")
;;

let joystick () = find "joystick"

(** What this browser remembers from one visit to the next. *)
module Memory : sig
  (** Whether someone has already seen the lesson here. *)
  val has_learned : unit -> bool

  val learned : unit -> unit
end = struct
  let key = Js.string "zamlbie.lesson"
  let done_ = "seen"

  (* Some browsers refuse to remember anything: it then lasts until the page is closed. *)
  let is_done = ref false

  let storage () =
    try Js.Optdef.to_option Dom_html.window##.localStorage with
    | Js_error.Exn _ -> None
  ;;

  let has_learned () =
    !is_done
    ||
    match storage () with
    | None -> false
    | Some storage ->
      (try Js.Opt.case (storage##getItem key) (fun () -> false) (fun _ -> true) with
       | Js_error.Exn _ -> false)
  ;;

  let learned () =
    is_done := true;
    try
      Option.iter (fun storage -> storage##setItem key (Js.string done_)) (storage ())
    with
    | Js_error.Exn _ -> ()
  ;;
end

(** What humans do to generators, as chosen in the menu. *)
let repair () =
  let chosen = value "repair" in
  match List.find_opt (fun (kind, _) -> Repair.word kind = chosen) Repair.kinds with
  | Some (kind, _) -> kind
  | None -> Rules.default_config.repair
;;

(** Calls [choose] when the player wants to play. *)
let on_choice choose =
  List.iter
    (fun (kind, name) ->
      let name = "Repair: " ^ String.lowercase_ascii name in
      let option = add_child "option" (find "repair") name in
      option##setAttribute (Js.string "value") (Js.string (Repair.word kind)))
    Repair.kinds;
  on_click (find "practise") (fun () -> choose Practise);
  on_click (find "create") (fun () ->
    let map =
      match value "map" with
      | "Rooms" -> `Rooms
      | "Maze" -> `Maze
      | "Cave" -> `Cave
      | "Warehouse" -> `Warehouse
      | _ -> `Mixed
    and max_player_count = Option.value (int_of_string_opt (value "players")) ~default:4 in
    choose (Create { Rules.default_config with map; max_player_count; repair = repair () }))
;;

open struct
  let shown_lobbies : Game_t.lobby_info list option ref = ref None
end

(** Why the open games can't be shown. *)
let show_no_lobbies reason =
  shown_lobbies := None;
  let games = find "games" in
  games##.innerHTML := Js.string "";
  add_lines games reason ~tone:Notice
;;

let show_lobbies lobbies choose =
  let games = find "games" in
  (* Changing a button while someone presses it would lose that. *)
  let is_new = !shown_lobbies <> Some lobbies in
  shown_lobbies := Some lobbies;
  if is_new then games##.innerHTML := Js.string "";
  match lobbies with
  | _ when not is_new -> ()
  | [] -> ()
  | lobbies ->
    List.iter
      (fun ({ game_id; current_players; max_players; _ } : Game_t.lobby_info) ->
        let button = add_child "button" games (Printf.sprintf "Join game %d" game_id) in
        button##.className := Js.string "yellow";
        button##setAttribute
          (Js.string "aria-label")
          (Js.string
             (Printf.sprintf "Game %d, %d of %d players" game_id current_players max_players));
        ignore (add_child "span" button (Printf.sprintf "%d/%d" current_players max_players));
        on_click button (fun () -> choose (Join game_id)))
      lobbies
;;

let on_leave f = List.iter (fun id -> on_click (find id) f) [ "leave"; "stop" ]
let on_play_again f = on_click (find "again") f

let on_act f =
  (* A click comes late. *)
  (find "act")##.onpointerdown
  := Dom_html.handler (fun _ ->
    f ();
    Js._false)
;;

let show_home ?(notice = "") () =
  List.iter (fun id -> hide (find id)) [ "hud"; "act"; "leave"; "invite"; "recap" ];
  List.iter (fun id -> show (find id)) [ "home"; "menu" ];
  add_class Dom_html.document##.body "at-home";
  write (find "notice") notice;
  (if notice = "" then hide else show) (find "notice-line")
;;

(** Without a way to do anything: the game can't run. *)
let show_failure reason =
  show (find "home");
  hide (find "menu");
  show (find "notice-line");
  write (find "notice") reason
;;

open struct
  (* What is on the page, not to write it again. *)
  let shown_labels : (News.tone * string) list ref = ref []
end

let show_game () =
  List.iter
    (fun id -> hide (find id))
    [ "home"; "invite"; "recap"; "lesson"; "learned"; "plan" ];
  List.iter (fun id -> show (find id)) [ "hud"; "act"; "leave" ];
  shown_labels := [];
  (find "status")##.innerHTML := Js.string "";
  List.iter (fun id -> hide (find id)) [ "advice"; "noise" ];
  remove_class (find "news") "on";
  remove_class Dom_html.document##.body "at-home"
;;

open struct
  let news_ends : Dom_html.timeout_id_safe option ref = ref None
end

let show_news text =
  let news = find "news" in
  write (find "news-text") text;
  add_class news "on";
  Option.iter Dom_html.clearTimeout !news_ends;
  let fade () = remove_class news "on" in
  news_ends := Some (Dom_html.setTimeout fade (float News.duration))
;;

open struct
  (* What is on the page, not to write it again. *)
  let shown_plan : Plan.t option ref = ref None

  let is_inside () =
    match !shown_plan with
    | Some (Panel _) -> true
    | Some (Breakers _) | None -> false
  ;;

  (* What the button is for, but in a panel. *)
  let outside = ref "Act"
end

(** Where the arrow is, from the player, in rows. It moves aside for what matters more. *)
module Signpost : sig
  val place : Scene.t -> x:int -> y:int -> #(float * float)
end = struct
  (* The pixels of cells are twice as high as they are wide. *)
  let rows_across = float Cells.width /. float (2 * Cells.height)

  let matters scene ~x ~y =
    match Scene.remembered scene ~x ~y with
    | Some (Generator _ | Exit_open | Exit_closed | Stairs_up | Stairs_down) -> true
    | Some _ | None ->
      List.exists (fun (who : Scene.character) -> who.x = x && who.y = y) (Scene.characters scene)
  ;;

  (* Things are drawn from the row above theirs. *)
  let hides scene ~at_x ~at_y =
    let is_hidden = ref false in
    for x = -8 to 8 do
      for y = -6 to 6 do
        if Float.abs ((float x *. rows_across) -. at_x) < 3.
           && float y > at_y -. 1.
           && float y < at_y +. 1.6
           && matters scene ~x ~y
        then is_hidden := true
      done
    done;
    !is_hidden
  ;;

  let place scene ~x ~y =
    let at_x = 5. *. float x
    and at_y = 3.6 *. float y in
    let aside by = if x = 0 then #(at_x +. (2. *. by), at_y) else #(at_x, at_y +. by) in
    let rec first = function
      | [] -> #(at_x, at_y)
      | by :: others ->
        let #(at_x, at_y) = aside by in
        if hides scene ~at_x ~at_y then first others else #(at_x, at_y)
    in
    first [ 0.; 2.; -2.; 3.5; -3.5 ]
  ;;
end

(** What the player should know about a scene. [link] is for others to come. *)
let show_status scene ~link =
  let status = find "status"
  and advice = find "advice"
  and act = find "act" in
  hide (find "recap");
  let is_waiting = (Scene.status scene).stage = Waiting in
  (match link with
   | Some link when is_waiting ->
     write (find "link") link;
     show (find "invite")
   | Some _ | None -> hide (find "invite"));
  (* There is nothing to do yet, and it would be over the link. *)
  (if is_waiting then hide else show) act;
  let labels = News.labels scene in
  if labels <> !shown_labels
  then (
    shown_labels := labels;
    status##.innerHTML := Js.string "";
    List.iter (fun (tone, text) -> set_tape (add_child "span" status text) tone) labels);
  let noise = find "noise" in
  (match News.noise scene with
   | None -> hide noise
   | Some (text, (x, y)) ->
     write noise text;
     let #(at_x, at_y) = Signpost.place scene ~x ~y in
     let place = Printf.sprintf "--side:%d;--x:%.1f;--y:%.1f" x at_x at_y in
     noise##setAttribute (Js.string "style") (Js.string place);
     show noise);
  let action = News.action scene in
  outside
  := (match action with
      | Some Pull_breaker -> "Pull"
      | Some Open_panel -> "Open"
      | Some Drop_shelf -> "Drop"
      | Some Lunge -> "Lunge"
      | None -> "Act");
  if not (is_inside ()) then write act !outside;
  (if Option.is_some action then add_class else remove_class) act "useful";
  match News.advice scene with
  | Some text when not
                   (has_fingers ()
                    && String.starts_with ~prefix:"SPACE" text) ->
    write advice text;
    show advice
  | Some _ | None -> hide advice
;;

open struct
  let picture_of_breakers lamps side =
    let place side = (75 + (46 * Sides.dx side), 60 + (40 * Sides.dy side)) in
    let lamp other =
      match Sides.get lamps other with
      | No_lamp -> ""
      | (Dark | Lit) as lamp ->
        let x, y = place other in
        Printf.sprintf
          {|<rect class="lamp%s" x="%d" y="%d" width="28" height="18"/>|}
          (if lamp = Lit then " lit" else "")
          (x - 14)
          (y - 9)
    in
    let x, y = place side in
    Printf.sprintf
      {|<svg width="150" height="120" viewBox="-12 -12 174 144"><rect class="machine" x="50" y="40" width="50" height="40"/>%s<path class="you" d="M%d %dm-3 -12h6v6h-6zm-3 7h12v8h-3v7h-6v-7h-3z"/></svg><div id="pull"><i></i></div>|}
      (String.concat "" (List.map lamp Sides.all))
      (x + (24 * Sides.dx side))
      (y + (20 * Sides.dy side))
  ;;

  let picture_of_panel { Board.panel; cursor } =
    let cell i =
      let { Puzzle.face; quarters; is_lit } = Panel.cell panel i in
      Printf.sprintf
        {|<i data-tile="%d" class="%s%s"><svg width="56" height="56" viewBox="0 0 52 52" style="transform:rotate(%ddeg)">%s</svg></i>|}
        i
        (if is_lit then "live" else "")
        (if cursor = Some i then " on" else "")
        (90 * quarters)
        (match face with
         | Straight -> {|<path class="wire" d="M0 26H52"/>|}
         | Bent -> {|<path class="wire" d="M26 0V26H52"/>|})
    in
    let ends = {|<span class="end in"></span><span class="end out"></span>|} in
    Printf.sprintf
      {|<p class="lines"><span class="tape">%s</span></p><div class="tiles">%s%s</div><p class="lines"><span class="tape yellow">%s</span></p>|}
      (if Panel.is_solved panel then "It works!" else Panel.title panel)
      (String.concat "" (List.init Puzzle.cells cell))
      (if Panel.has_ends panel then ends else "")
      (if has_fingers () then "Tap, or walk away" else "Hold SPACE to get out")
  ;;
end

open struct
  (* It gets there little by little, by the next view. *)
  let show_pull (pull : Repair.pull) =
    let percent, look =
      match pull with
      | Idle -> (0, "")
      | Mine percent -> (percent, "on")
      | Theirs percent -> (percent, "on theirs")
    in
    let bar = Js.Opt.case (find "pull")##.firstChild (fun () -> find "pull") Js.Unsafe.coerce in
    bar##.style##.width := Js.string (Printf.sprintf "%d%%" percent);
    (find "pull")##.className := Js.string look
  ;;
end

(** The generator that the player repairs, up close. This is for each frame. *)
let show_plan (now : Plan.t option) =
  if now <> !shown_plan
  then (
    let before = !shown_plan in
    shown_plan := now;
    let plan = find "plan" in
    (match now with
    | None -> hide plan
    | Some now ->
      (match now with
       | Breakers { lamps; side; pull } ->
         (match before with
          | Some (Breakers before) when before.lamps = lamps && before.side = side -> ()
          | Some _ | None -> plan##.innerHTML := Js.string (picture_of_breakers lamps side));
         show_pull pull
       | Panel look ->
         plan##.innerHTML := Js.string (picture_of_panel look);
         (if Panel.is_solved look.panel then add_class else remove_class) plan "solved");
      show plan);
    (* What is written elsewhere is about the outside. *)
    write (find "act") (if is_inside () then "Back" else !outside);
    (if is_inside () then add_class else remove_class) (find "hud") "inside")
;;

(** Calls [pull] when the player touches the breakers, and [press] with the cell they touch. *)
let on_plan ~pull ~press =
  (* As soon as it is touched: a click would only come later. *)
  (find "plan")##.onpointerdown
  := Dom_html.handler (fun event ->
    Dom.preventDefault event;
    let tile =
      Js.Opt.bind event##.target (fun target ->
        (Js.Unsafe.coerce target)##closest (Js.string "[data-tile]"))
    in
    (match !shown_plan with
     | Some (Breakers _) -> pull ()
     | Some (Panel _) ->
       Js.Opt.iter tile (fun (tile : Dom_html.element Js.t) ->
         let tile = Js.Opt.to_option (tile##getAttribute (Js.string "data-tile")) in
         Option.iter press (Option.bind tile (fun tile -> int_of_string_opt (Js.to_string tile))))
     | None -> ());
    Js._false)
;;

(** What to do now, for those who learn. *)
let show_lesson step ~repair ~can_act =
  let steps = find "lesson-steps" in
  let rec count i = function
    | [] -> i
    | other :: _ when other = step -> i
    | _ :: others -> count (i + 1) others
  in
  let now = count 0 Lesson.steps in
  steps##.innerHTML := Js.string "";
  List.iteri
    (fun i _ -> if i <= now then add_class (add_child "i" steps "") "on" else ignore (add_child "i" steps ""))
    Lesson.steps;
  write
    (find "lesson-now")
    (Lesson.explain step ~repair ~has_fingers:(has_fingers ()) ~can_act);
  show (find "lesson")
;;

(** The end of the lesson. [goes_on] is whether a game comes next. *)
let show_learned ~escaped ~goes_on =
  hide (find "lesson");
  hide (find "advice");
  write (find "learned-title") (if escaped then "You got out!" else "Too late");
  write
    (find "learned-text")
    "Zombies hear repairs, and the edges beat red when one is near. If it catches you, you \
     turn!";
  write (find "go-on") (if goes_on then "Play" else "Menu");
  show (find "learned")
;;

let on_lesson ~learn ~go_on =
  List.iter (fun id -> on_click (find id) learn) [ "learn"; "learn-again" ];
  List.iter (fun id -> on_click (find id) go_on) [ "skip"; "go-on" ]
;;

(** Between two games. *)
let show_recap (standing : Standing.t) ~waited =
  hide (find "invite");
  hide (find "advice");
  show (find "recap");
  let text = find "recap-text" in
  text##.innerHTML := Js.string "";
  (match Recap.result standing with
   | [] -> ()
   | title :: others ->
     let tone : News.tone =
       match standing.result.fate with
       | Escaped -> Way_out
       | Infected | Left_behind | First_zombie -> Danger
     in
     add_lines text title ~look:"title" ~tone;
     List.iter (add_lines text) others);
  add_lines text (Recap.score standing);
  add_lines text (Recap.others standing ~waited) ~tone:Notice;
  let again = find "again" in
  write again (if standing.is_ready then "Ready…" else "Play again")
;;

(** The link to a game, and the game of the link the page was opened with. *)
let link_to game =
  let location = Dom_html.window##.location in
  Printf.sprintf
    "%s//%s%s#%d"
    (Js.to_string location##.protocol)
    (Js.to_string location##.host)
    (Js.to_string location##.pathname)
    game
;;

let linked_game () =
  let hash = Js.to_string Dom_html.window##.location##.hash in
  if hash = ""
  then None
  else int_of_string_opt (String.sub hash 1 (String.length hash - 1))
;;

let on_new_link f =
  Dom_html.window##.onhashchange
  := Dom_html.handler (fun _ ->
    f ();
    Js._true)
;;

let forget_link () =
  let window = Dom_html.window in
  window##.history##replaceState
    Js.null
    (Js.string "")
    (Js.some window##.location##.pathname)
;;

let on_copy () =
  let copy = find "copy" in
  on_click copy (fun () ->
    if Clipboard.is_supported ()
    then (
      let text = Js.Opt.get (find "link")##.textContent (fun () -> Js.string "") in
      ignore ((Clipboard.clipboard ())##writeText text);
      write copy "Copied!";
      ignore
        (Dom_html.setTimeout (fun () -> write copy "Copy the link") 2000.
         : Dom_html.timeout_id_safe))
    else write copy "Select it to copy it")
;;
