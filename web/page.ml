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

  let write_all tag parent texts =
    parent##.innerHTML := Js.string "";
    List.iter (fun text -> ignore (add_child tag parent text)) texts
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

(** Calls [choose] when the player wants to play. *)
let on_choice choose =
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
    choose (Create { Rules.default_config with map; max_player_count }))
;;

open struct
  let shown_lobbies : Game_t.lobby_info list option ref = ref None
end

(** Why the open games can't be shown. *)
let show_no_lobbies reason =
  shown_lobbies := None;
  write (find "games") reason
;;

let show_lobbies lobbies choose =
  let games = find "games" in
  (* Changing a button while someone presses it would lose that. *)
  let is_new = !shown_lobbies <> Some lobbies in
  shown_lobbies := Some lobbies;
  if is_new then games##.innerHTML := Js.string "";
  match lobbies with
  | _ when not is_new -> ()
  | [] -> ignore (add_child "span" games "None now. Create one and send the link!")
  | lobbies ->
    List.iter
      (fun ({ game_id; current_players; max_players; _ } : Game_t.lobby_info) ->
        let button = add_child "button" games (Printf.sprintf "Game %d" game_id) in
        ignore
          (add_child
             "span"
             button
             (Printf.sprintf "%d of %d players" current_players max_players));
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
  (if notice = "" then hide else show) (find "notice")
;;

(** Without a way to do anything: the game can't run. *)
let show_failure reason =
  show (find "home");
  hide (find "menu");
  show (find "notice");
  write (find "notice") reason
;;

let show_game () =
  List.iter (fun id -> hide (find id)) [ "home"; "invite"; "recap" ];
  List.iter (fun id -> show (find id)) [ "hud"; "act"; "leave" ];
  write_all "span" (find "status") [];
  hide (find "advice");
  remove_class (find "news") "on";
  remove_class Dom_html.document##.body "at-home"
;;

open struct
  let news_ends : Dom_html.timeout_id_safe option ref = ref None
end

let show_news text =
  let news = find "news" in
  write news text;
  add_class news "on";
  Option.iter Dom_html.clearTimeout !news_ends;
  let fade () = remove_class news "on" in
  news_ends := Some (Dom_html.setTimeout fade 4000.)
;;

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
  let parts = if is_waiting then [] else News.status scene in
  let before = Js.to_string (Js.Opt.get status##.textContent (fun () -> Js.string "")) in
  if String.concat "" parts <> before then write_all "span" status parts;
  let action = News.action scene in
  write
    act
    (match action with
     | Some Drop_shelf -> "DROP SHELF"
     | Some Lunge -> "LUNGE"
     | None -> "ACT");
  (if Option.is_some action then add_class else remove_class) act "useful";
  match News.advice scene with
  | Some text when not (String.starts_with ~prefix:"SPACE" text && has_fingers ()) ->
    write advice text;
    show advice
  | Some _ | None -> hide advice
;;

(** Between two games. *)
let show_recap (standing : Standing.t) ~waited =
  hide (find "invite");
  hide (find "advice");
  show (find "recap");
  write_all
    "p"
    (find "recap-text")
    (Recap.result standing @ [ Recap.score standing; Recap.others standing ~waited ]);
  let again = find "again" in
  write again (if standing.is_ready then "Waiting for the others…" else "Play again")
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
