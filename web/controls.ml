(** Turns keys and fingers into commands. A key that is held keeps going, and of two of them
    the last one wins. *)

open Js_of_ocaml

(** In seconds, from the same start as those that are given to {!Stage}. *)
let now () = Js.to_float Performance.performance##now /. 1000.

include (struct
  type direction =
    { move : Game.move;
      since : float
    }

  type t =
    { send : Protocol.command -> unit;
      hold : since:float -> unit;
      is_inside : unit -> bool;
      joystick : Dom_html.element Js.t;
      (* The last one first. *)
      mutable held : direction list;
      (* What was asked for since the last view. *)
      mutable asked : Game.move option;
      mutable is_on : bool;
      (* When the space bar went down, if it still is. *)
      mutable space : float option;
      (* The finger that steers, and where it started. *)
      mutable finger : (int * float * float) option
    }

  (* A tap is for a single step, even if a view comes in the middle of it. *)
  let tap = 0.18

  (* Then a key is held, and no longer pressed. *)
  let long = 0.45

  let after seconds f =
    ignore (Dom_html.setTimeout f (1000. *. seconds) : Dom_html.timeout_id_safe)
  ;;

  let press_space t =
    let since = now () in
    t.space <- Some since;
    t.send Act;
    after long (fun () -> if t.space = Some since then t.hold ~since)
  ;;

  let ask t move =
    t.asked <- Some move;
    t.send (Move move)
  ;;

  let press t move =
    match t.held with
    | { move = last; _ } :: _ when last = move -> ()
    | held ->
      let others = List.filter (fun direction -> direction.move <> move) held in
      t.held <- { move; since = now () } :: others;
      ask t move
  ;;

  let release t move =
    let last = List.nth_opt t.held 0 in
    t.held <- List.filter (fun direction -> direction.move <> move) t.held;
    match (last, t.held) with
    | _ when t.is_inside () -> ()
    (* Back to the one that is still held. *)
    | Some last, { move = other; _ } :: _ when last.move = move -> ask t other
    | _ -> ()
  ;;

  let release_all t =
    t.held <- [];
    t.space <- None;
    t.finger <- None;
    t.joystick##.classList##remove (Js.string "on")
  ;;

  let next_view t =
    t.asked <- None;
    match t.held with
    | [] -> ()
    | _ when t.is_inside () -> ()
    | { move; since } :: _ ->
      if now () -. since >= tap
      then ask t move
      else (
        (* Too early to tell, but there is time until the next one. *)
        let ask_later () =
          match t.held with
          | direction :: _ when direction.move = move && direction.since = since ->
            if Option.is_none t.asked && not (t.is_inside ()) then ask t move
          | _ -> ()
        in
        after (tap -. (now () -. since)) ask_later)
  ;;

  let goes t =
    match (t.asked, t.held) with
    | _ when t.is_inside () -> None
    | (Some _ as move), _ -> move
    | None, { move; _ } :: _ -> Some move
    | None, [] -> None
  ;;

  (* By their place on the keyboard, for letters. *)
  let move_of_key = function
    | "ArrowUp" | "KeyW" -> Some `Up
    | "ArrowDown" | "KeyS" -> Some `Down
    | "ArrowLeft" | "KeyA" -> Some `Left
    | "ArrowRight" | "KeyD" -> Some `Right
    | _ -> None
  ;;

  let on target name f =
    ignore
      (Dom_events.listen target (Dom_events.Typ.make name) (fun _ event ->
         f event;
         true)
       : Dom_events.listener)
  ;;

  let listen_to_keys t =
    let code (event : Dom_html.keyboardEvent Js.t) =
      Js.Optdef.case event##.code (fun () -> "") Js.to_string
    in
    let window = Dom_html.window in
    on window "keydown" (fun (event : Dom_html.keyboardEvent Js.t) ->
      let is_shortcut =
        Js.to_bool event##.ctrlKey || Js.to_bool event##.metaKey || Js.to_bool event##.altKey
      in
      if t.is_on && not is_shortcut
      then (
        let is_first = not (Js.to_bool (Js.Unsafe.coerce event)##._repeat) in
        match (code event, move_of_key (code event)) with
        | _, Some move ->
          Dom.preventDefault event;
          if is_first then press t move
        | "Space", None ->
          Dom.preventDefault event;
          if is_first then press_space t
        | ("Enter" | "NumpadEnter"), None -> if is_first then t.send Ready
        | "Escape", None -> t.send Quit
        | _, None -> ()));
    on window "keyup" (fun event ->
      if code event = "Space" then t.space <- None;
      Option.iter (release t) (move_of_key (code event)));
    (* It will never know when the keys were released. *)
    on window "blur" (fun (_ : Dom_html.event Js.t) -> release_all t);
    on Dom_html.document "visibilitychange" (fun (_ : Dom_html.event Js.t) -> release_all t)
  ;;

  (* Wherever a finger lands is the middle of a joystick, which follows if it goes far. *)
  let listen_to_fingers t (screen : Dom_html.element Js.t) =
    let furthest = 56.
    and least = 14. in
    let place (element : Dom_html.element Js.t) ~x ~y =
      element##.style##.transform
      := Js.string (Printf.sprintf "translate(%.1fpx,%.1fpx)" x y)
    in
    let x (event : Dom_html.pointerEvent Js.t) = Js.to_float event##.clientX
    and y (event : Dom_html.pointerEvent Js.t) = Js.to_float event##.clientY in
    let knob () =
      Js.Opt.case t.joystick##.firstChild (fun () -> t.joystick) Js.Unsafe.coerce
    in
    on screen "pointerdown" (fun event ->
      let is_main = Js.Unsafe.get event "button" = 0 in
      if t.is_on && is_main && Option.is_none t.finger
      then (
        t.finger <- Some (event##.pointerId, x event, y event);
        place t.joystick ~x:(x event) ~y:(y event);
        place (knob ()) ~x:0. ~y:0.;
        t.joystick##.classList##add (Js.string "on")));
    on Dom_html.window "pointermove" (fun event ->
      match t.finger with
      | Some (finger, from_x, from_y) when finger = event##.pointerId ->
        let dx = x event -. from_x
        and dy = y event -. from_y in
        let far = Float.hypot dx dy in
        let k = if far > furthest then 1. -. (furthest /. far) else 0. in
        let from_x = from_x +. (k *. dx)
        and from_y = from_y +. (k *. dy) in
        t.finger <- Some (finger, from_x, from_y);
        place t.joystick ~x:from_x ~y:from_y;
        place (knob ()) ~x:(x event -. from_x) ~y:(y event -. from_y);
        if far >= least
        then (
          let is_across =
            (* It takes a clear gesture to turn, or else it would hesitate in between. *)
            match t.held with
            | { move = `Left | `Right; _ } :: _ -> Float.abs dx *. 1.3 > Float.abs dy
            | { move = `Up | `Down; _ } :: _ -> Float.abs dx > Float.abs dy *. 1.3
            | [] -> Float.abs dx > Float.abs dy
          in
          let move =
            if is_across
            then if dx > 0. then `Right else `Left
            else if dy > 0.
            then `Down
            else `Up
          in
          t.held <- List.filter (fun direction -> direction.move = move) t.held;
          (* Fingers press what they touch in a panel. Here, they walk away. *)
          if t.is_inside () then t.send Quit;
          press t move)
      | Some _ | None -> ());
    let lift event =
      match t.finger with
      | Some (finger, _, _) when finger = event##.pointerId -> release_all t
      | Some _ | None -> ()
    in
    on Dom_html.window "pointerup" lift;
    on Dom_html.window "pointercancel" lift
  ;;

  let create ~screen ~joystick ~send ~hold ~is_inside =
    let t =
      { send; hold; is_inside; joystick; held = []; asked = None; is_on = false; space = None;
        finger = None }
    in
    listen_to_keys t;
    listen_to_fingers t screen;
    t
  ;;

  let turn t ~on =
    if t.is_on <> on
    then (
      t.is_on <- on;
      t.asked <- None;
      release_all t)
  ;;
end :
sig
  type t

  (** Fingers steer from anywhere on the [screen], and [joystick] shows how. It is off until
      it is turned on. *)
  val create
    :  screen:Dom_html.element Js.t
    -> joystick:Dom_html.element Js.t
    -> send:(Protocol.command -> unit)
    -> hold:(since:float -> unit)  (** The space bar went down then, and still is. *)
    -> is_inside:(unit -> bool)
         (** A panel, where arrows only go one step each time. *)
    -> t

  val turn : t -> on:bool -> unit

  (** To call when a view comes: each one is for a single step. *)
  val next_view : t -> unit

  (** Where the player is about to go. *)
  val goes : t -> Game.move option
end)
