(** The scenes behind the menu and the end of a game. A still picture is there at once, and
    starts to move when all of it has come. They are made by web/art/make/scenes.py. *)

open Js_of_ocaml

type scene =
  | Title
  | Escaped
  | Caught

open struct
  let name = function
    | Title -> "title"
    | Escaped -> "escaped"
    | Caught -> "caught"
  ;;

  let matches query =
    Js.to_bool (Dom_html.window##matchMedia (Js.string query))##.matches
  ;;

  let find id = Dom_html.getElementById_exn id
  let shown = ref None

  (* The browser takes the one that suits the shape of the page, also when it is turned. *)
  let set_files scene kind =
    let file shape = Js.string (Printf.sprintf "art/%s-%s.%s" (name scene) shape kind) in
    (find "backdrop-tall")##setAttribute (Js.string "srcset") (file "tall");
    (find "backdrop-wide")##setAttribute (Js.string "src") (file "wide")
  ;;

  (* Only the one that is seen: they are much larger than the rest of the page. *)
  let get_it_moving scene =
    let media = Js.string "media" in
    let query =
      Js.Opt.case ((find "backdrop-tall")##getAttribute media) (fun () -> "") Js.to_string
    in
    let shape = if matches query then "tall" else "wide" in
    let film = Dom_html.createImg Dom_html.document in
    film##.onload
    := Dom_html.handler (fun _ ->
      if !shown = Some scene then set_files scene "webp";
      Js._true);
    film##.src := Js.string (Printf.sprintf "art/%s-%s.webp" (name scene) shape)
  ;;
end

let hide () =
  shown := None;
  (find "backdrop")##setAttribute (Js.string "hidden") (Js.string "")
;;

(** It goes on if it is already there. *)
let show scene =
  if !shown <> Some scene
  then (
    shown := Some scene;
    set_files scene "png";
    (find "backdrop")##removeAttribute (Js.string "hidden");
    if not (matches "(prefers-reduced-motion: reduce)") then get_it_moving scene)
;;
