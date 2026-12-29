(** Browsers do to pages what makes no sense in a game: they enlarge them, open menus on what
    is pressed for long, and go back when a thumb comes from the side. Not here. *)

open Js_of_ocaml

open struct
  let window = Js.Unsafe.coerce Dom_html.window
  let document = Js.Unsafe.coerce Dom_html.document

  (* Without [passive], browsers don't let anyone prevent what fingers and wheels do. *)
  let listen target name f =
    let options = object%js val passive = Js._false end in
    ignore
      (Js.Unsafe.meth_call
         target
         "addEventListener"
         [| Js.Unsafe.inject (Js.string name);
            Js.Unsafe.inject (Js.wrap_callback f);
            Js.Unsafe.inject options
         |])
  ;;

  let is_within selector event =
    Js.Opt.test (event##.target##closest (Js.string selector))
  ;;

  (* What takes time in a browser may fail, and nothing here is worth telling. *)
  let ignore_failure promise =
    ignore
      (Js.Unsafe.meth_call
         promise
         "catch"
         [| Js.Unsafe.inject (Js.wrap_callback (fun _ -> ())) |])
  ;;

  let is_visible () = Js.to_string document##.visibilityState = "visible"
end

(** To call once. The keys that enlarge a page still work: whoever presses them means it. *)
let behave_like_a_game () =
  let prevent event = ignore event##preventDefault in
  let prevent_if is_wrong event = if is_wrong event then prevent event in
  (* Styles are enough for most browsers. Those of iPhones also have their own events, and
     the touchpads of computers turn a wheel with a key that nobody holds. *)
  List.iter
    (fun name -> listen document name prevent)
    [ "gesturestart"; "gesturechange"; "gestureend"; "dragstart" ];
  listen document "touchmove" (prevent_if (fun event -> event##.touches##.length > 1));
  listen window "wheel" (prevent_if (fun event -> Js.to_bool event##.ctrlKey));
  (* No magnifying glass, nor the page before when a thumb starts from the side. *)
  listen document "touchstart" (prevent_if (is_within "#screen"));
  listen document "contextmenu" (prevent_if (fun event -> not (is_within "#link" event)))
;;

(** Phones turn their screen off when nobody touches it, and humans hide without moving. *)
module Screen : sig
  val stay_on : bool -> unit
end = struct
  let is_wanted = ref false
  let lock = ref None

  let release () =
    Option.iter (fun lock -> ignore_failure lock##release) !lock;
    lock := None
  ;;

  let ask () =
    let locks = document##.defaultView##.navigator##.wakeLock in
    if Js.Optdef.test locks
    then
      ignore_failure
        ((locks##request (Js.string "screen"))##then_
           (Js.wrap_callback (fun given ->
              release ();
              lock := Some given;
              if not !is_wanted then release ())))
  ;;

  (* The browser takes it back each time the page is hidden. *)
  let () =
    listen document "visibilitychange" (fun _ -> if !is_wanted && is_visible () then ask ())
  ;;

  let stay_on wanted =
    if wanted <> !is_wanted
    then (
      is_wanted := wanted;
      if wanted then ask () else release ())
  ;;
end

(** The button of phones to go back, or that of the browser: out of a game, it must lead to
    the menu and not out of the site. *)
module Way_back : sig
  (** The player leaves the menu. *)
  val open_ : unit -> unit

  (** They are in the menu again. This also forgets the link that the page was opened with. *)
  val close : unit -> unit

  (** Not called after [close]. *)
  val on_back : (unit -> unit) -> unit
end = struct
  (* The menu and what is behind it are two pages for the browser, both at this address. *)
  let menu = "menu"
  let is_away = ref false

  let write_menu () =
    window##.history##replaceState
      (Js.string menu)
      (Js.string "")
      window##.location##.pathname
  ;;

  let open_ () =
    if not !is_away
    then (
      is_away := true;
      let address = window##.location##.href in
      ignore (write_menu ());
      ignore (window##.history##pushState Js.null (Js.string "") address))
  ;;

  let close () =
    ignore (write_menu ());
    if !is_away
    then (
      is_away := false;
      ignore window##.history##back)
  ;;

  let on_back f =
    listen window "popstate" (fun event ->
      (* A new link also comes here, but not from the menu. *)
      if !is_away && Js.Unsafe.equals event##.state (Js.string menu)
      then (
        is_away := false;
        f ()))
  ;;
end
