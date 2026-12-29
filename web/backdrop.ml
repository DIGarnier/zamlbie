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
  let file scene shape kind = Printf.sprintf "art/%s-%s.%s" (name scene) shape kind

  (* What has come, for the browser to keep it at hand. *)
  let here : (string, Dom_html.imageElement Js.t) Hashtbl.t = Hashtbl.create 8

  let get file ~f =
    if Hashtbl.mem here file
    then f ()
    else (
      let picture = Dom_html.createImg Dom_html.document in
      picture##.onload
      := Dom_html.handler (fun _ ->
        Hashtbl.replace here file picture;
        f ();
        Js._true);
      picture##.src := Js.string file)
  ;;

  (* The browser takes the one that suits the shape of the page, also when it is turned. *)
  let set_files scene kind =
    let file shape = Js.string (file scene shape kind) in
    (find "backdrop-tall")##setAttribute (Js.string "srcset") (file "tall");
    (find "backdrop-wide")##setAttribute (Js.string "src") (file "wide")
  ;;

  let shape () =
    let query =
      Js.Opt.case
        ((find "backdrop-tall")##getAttribute (Js.string "media"))
        (fun () -> "")
        Js.to_string
    in
    if matches query then "tall" else "wide"
  ;;

  let is_still () = matches "(prefers-reduced-motion: reduce)"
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
    let shape = shape () in
    let film = file scene shape "webp" in
    set_files scene (if Hashtbl.mem here film && not (is_still ()) then "webp" else "png");
    (find "backdrop")##removeAttribute (Js.string "hidden");
    (* Only the one that is seen: they are much larger than the rest of the page. *)
    if not (is_still ())
    then get film ~f:(fun () -> if !shown = Some scene then set_files scene "webp");
    (* The still ones are small. The end of a game must not wait for them. *)
    List.iter
      (fun other -> get (file other shape "png") ~f:ignore)
      [ Escaped; Caught ])
;;
