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

  (* What is chosen of the buttons that go together. *)
  let value name =
    let query = Js.string (Printf.sprintf "input[name=%s]:checked" name) in
    let chosen = Js.Opt.bind (Dom_html.document##querySelector query) Dom_html.CoerceTo.input in
    Js.Opt.case chosen (fun () -> "") (fun input -> Js.to_string input##.value)
  ;;
end

type choice =
  | Play  (** With whoever is there. *)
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

open struct
  type screen =
    | Home
    | New_game
    | Waiting
    | Game
    | Learned
    | Recap

  let screens =
    [ (Home, [ "home" ]);
      (New_game, [ "new-game" ]);
      (Waiting, [ "waiting" ]);
      (Game, [ "screen"; "hud"; "act"; "leave" ]);
      (Learned, [ "learned" ]);
      (Recap, [ "recap" ])
    ]
  ;;

  let go_to screen =
    List.iter
      (fun (other, ids) ->
        List.iter (fun id -> (if other = screen then show else hide) (find id)) ids)
      screens
  ;;
end

(** Calls [choose] when the player wants to play. *)
let on_choice choose =
  let choices = [ ("play", Play); ("practise", Practise) ] in
  List.iter (fun (id, choice) -> on_click (find id) (fun () -> choose choice)) choices;
  on_click (find "new") (fun () ->
    Device.Way_back.open_ ();
    go_to New_game);
  on_click (find "back") (fun () ->
    Device.Way_back.close ();
    go_to Home);
  on_click (find "create") (fun () ->
    let map =
      match value "map" with
      | "Rooms" -> `Rooms
      | "Maze" -> `Maze
      | "Cave" -> `Cave
      | "Warehouse" -> `Warehouse
      | _ -> `Mixed
    and max_player_count = Option.value (int_of_string_opt (value "players")) ~default:4
    and repair =
      let chosen = value "repair" in
      match List.find_opt (fun (kind, _) -> Repair.word kind = chosen) Repair.kinds with
      | Some (kind, _) -> kind
      | None -> Rules.default_config.repair
    in
    choose (Create { Rules.default_config with map; max_player_count; repair }))
;;

(** What the player should know before they do anything. *)
let show_notice text =
  write (find "notice") text;
  (if text = "" then hide else show) (find "notice-line")
;;

(** How many players wait for someone else to come. *)
let show_waiting_players count =
  let players = find "waiting-players" in
  write players (Printf.sprintf "%d waiting" count);
  (if count = 0 then hide else show) players
;;

let on_leave f = List.iter (fun id -> on_click (find id) f) [ "leave"; "stop"; "stop-waiting" ]

(** For the next game to start. *)
let on_ready f = List.iter (fun id -> on_click (find id) f) [ "again"; "start" ]

let on_act f =
  (* A click comes late. *)
  (find "act")##.onpointerdown
  := Dom_html.handler (fun _ ->
    f ();
    Js._false)
;;

(** They touch the label of their flare, when there is a use for it. *)
let on_throw f =
  (find "status")##.onpointerdown
  := Dom_html.handler (fun event ->
    let is_flare (label : Dom_html.element Js.t) =
      label##.className = Js.string (tape Notice)
    in
    if Js.Opt.case event##.target (fun () -> false) is_flare then f ();
    Js._false)
;;

let show_home ?(notice = "") () =
  Backdrop.show Title;
  go_to Home;
  show (find "menu");
  show_notice notice
;;

(** Without a way to do anything: the game can't run. *)
let show_failure reason =
  Backdrop.show Title;
  go_to Home;
  hide (find "menu");
  show_notice reason
;;

open struct
  (* What is on the page, not to write it again. *)
  let shown_labels : (News.tone * string) list ref = ref []
end

let show_game () =
  Backdrop.hide ();
  go_to Game;
  List.iter (fun id -> hide (find id)) [ "lesson"; "plan" ];
  shown_labels := [];
  (find "status")##.innerHTML := Js.string "";
  List.iter (fun id -> hide (find id)) [ "advice"; "noise" ];
  remove_class (find "news") "on"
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

(** What the player should know about a scene. *)
let show_status scene =
  let status = find "status"
  and advice = find "advice"
  and act = find "act" in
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
  let blindness = Printf.sprintf "--blindness:%.2f" (Glow.blindness scene) in
  (find "hud")##setAttribute (Js.string "style") (Js.string blindness);
  let action = News.action scene in
  outside
  := (match action with
      | Some Pull_breaker -> "Pull"
      | Some Open_panel -> "Open"
      | Some Drop_shelf -> "Block"
      | Some Throw_flare -> "Flare"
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
         | End -> {|<path class="wire" d="M26 0V26"/><path class="bulb" d="M16 16h20v20h-20z"/>|}
         | Straight -> {|<path class="wire" d="M0 26H52"/>|}
         | Bent -> {|<path class="wire" d="M26 0V26H52"/>|}
         | Tee -> {|<path class="wire" d="M26 0V52M26 26H52"/>|})
    in
    Printf.sprintf
      {|<p class="lines"><span class="tape">%s</span></p><div class="tiles">%s%s</div><p class="lines"><span class="tape yellow">%s</span></p>|}
      (if Panel.is_solved panel then "This side works!" else Panel.title panel)
      (String.concat "" (List.init Puzzle.cells cell))
      (if Panel.has_source panel then {|<span class="end"></span>|} else "")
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
         plan##.innerHTML := Js.string (picture_of_panel look));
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
let show_lesson step ~repair ~can_act ~is_open =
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
    (Lesson.explain step ~repair ~has_fingers:(has_fingers ()) ~can_act ~is_open);
  show (find "lesson")
;;

(** The end of the lesson. [goes_on] is whether a game comes next. *)
let show_learned ~escaped ~goes_on =
  Backdrop.show (if escaped then Escaped else Caught);
  let title = find "learned-title" in
  write title (if escaped then "You got out!" else "Too late");
  set_tape title (if escaped then Way_out else Danger);
  write
    (find "learned-text")
    "Zombies hear repairs, and the edges beat red when one is near. If it catches you, you \
     turn! Your one flare drives them off a generator or an open exit";
  write (find "go-on") (if goes_on then "Play" else "Menu");
  go_to Learned
;;

let on_lesson ~learn ~go_on =
  List.iter (fun id -> on_click (find id) learn) [ "learn"; "learn-again" ];
  List.iter (fun id -> on_click (find id) go_on) [ "skip"; "go-on" ]
;;

open struct
  let label_of { Recap.count; word; _ } =
    Printf.sprintf "%d %s" count (String.lowercase_ascii word)
  ;;

  (* The player comes first. *)
  let picture_of ({ Recap.count; role; is_yours; _ } as group) =
    Figure.row
      (List.init count (fun i ->
         if is_yours && i = 0 then Figure.Player role else Someone role))
      ~label:(label_of group)
  ;;

  let tone_of ({ is_out; is_yours; _ } : Recap.group) : News.tone =
    match (is_out, is_yours) with
    | true, true -> Way_out
    | true, false -> Plain
    | false, _ -> Danger
  ;;
end

(** Between two games. *)
let show_recap (standing : Standing.t) =
  let is_won = Recap.is_won standing in
  let title = find "recap-title" in
  write title (Recap.title standing);
  set_tape title (if is_won then Way_out else Danger);
  (* What humans see: zombies won if they are caught. *)
  Backdrop.show
    (if standing.result.escaped > 0 && (is_won || standing.result.fate = First_zombie)
     then Escaped
     else Caught);
  let groups = find "groups" in
  groups##.innerHTML := Js.string "";
  List.iter
    (fun group ->
      let place = add_child "div" groups "" in
      place##.innerHTML := Js.string (picture_of group);
      set_tape (add_child "span" place group.Recap.word) (tone_of group))
    (Recap.groups standing);
  let points = find "points" in
  points##.innerHTML := Js.string "";
  let write_points tone text = set_tape (add_child "span" points text) tone in
  (* Practice has no points. *)
  if standing.next.here > 0
  then (
    write_points News.Plain (Recap.gain standing);
    Option.iter (write_points News.Plain) (Recap.total standing));
  (if standing.next.is_ready then hide else show) (find "again");
  write (find "next-game") (Waiting.next_game standing.next ~waited:0);
  go_to Recap
;;

(** Before the first game. Without anyone there yet, [text] says what takes time. [link] is for
    others to come. *)
let show_waiting ?(text = "Joining…") (waiting : Waiting.t option) ~link =
  Backdrop.show Title;
  let here, seats, can_ask =
    match waiting with
    | Some waiting -> (waiting.here, waiting.seats, Waiting.can_ask waiting)
    | None -> (0, 1, false)
  in
  let figure i : Figure.look =
    if i >= here then Nobody else if i = 0 then Player Human else Someone Human
  in
  (find "crowd")##.innerHTML
  := Js.string
       (Figure.row (List.init seats figure) ~label:(Printf.sprintf "%d of %d" here seats));
  write
    (find "who-is-here")
    (Option.fold waiting ~none:text ~some:(Waiting.first_game ~waited:0));
  (if can_ask then show else hide) (find "start");
  (match link with
   | Some link when here > 0 && here < seats ->
     write (find "link") link;
     show (find "copy")
   | Some _ | None -> hide (find "copy"));
  go_to Waiting
;;

(** For the seconds that go by. *)
let count_down (what : [ `Before_first of Waiting.t | `After of Standing.t ]) ~waited =
  match what with
  | `Before_first waiting ->
    write (find "who-is-here") (Waiting.first_game waiting ~waited)
  | `After { next; _ } -> write (find "next-game") (Waiting.next_game next ~waited)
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

let on_copy () =
  let copy = find "copy"
  and navigator = Js.Unsafe.coerce Dom_html.window##.navigator in
  (* Phones know who to send it to. *)
  let can_share = has_fingers () && Js.Optdef.test navigator##.share in
  let label = if can_share then "Send the link" else "Copy the link" in
  write copy label;
  on_click copy (fun () ->
    let text = Js.Opt.get (find "link")##.textContent (fun () -> Js.string "") in
    if can_share
    then (
      let shared = navigator##share (object%js val url = text end) in
      (* They may change their mind. *)
      ignore (Js.Unsafe.meth_call shared "catch" [| Js.Unsafe.inject (Js.wrap_callback ignore) |]))
    else if Clipboard.is_supported ()
    then (
      ignore ((Clipboard.clipboard ())##writeText text);
      write copy "Copied!";
      ignore
        (Dom_html.setTimeout (fun () -> write copy label) 2000. : Dom_html.timeout_id_safe))
    else show (find "link"))
;;
