(** What the page and the server say to each other in JSON. Browsers do most of it by
    themselves, which makes the page smaller than with {!Message}. *)

open Js_of_ocaml

open struct
  exception Unexpected

  (* What is in a value, which can be anything. *)
  let get value name = Js.Unsafe.get value (Js.string name)
  let is kind value = Js.to_string (Js.typeof value) = kind
  let string value = if is "string" value then Js.to_string (Js.Unsafe.coerce value) else raise Unexpected

  let int value =
    let number = if is "number" value then Js.to_float (Js.Unsafe.coerce value) else nan in
    if Float.is_integer number then Float.to_int number else raise Unexpected
  ;;

  let list f value =
    if Js.to_bool (Js.Unsafe.global##._Array##isArray value)
    then List.map f (Array.to_list (Js.to_array (Js.Unsafe.coerce value)))
    else raise Unexpected
  ;;

  let lobby value =
    { Game_t.game_id = int (get value "game_id");
      current_players = int (get value "current_players");
      max_players = int (get value "max_players");
      config_preview = string (get value "config_preview")
    }
  ;;

  let read text f =
    match f (Js._JSON##parse (Js.string text)) with
    | value -> Some value
    | exception (Unexpected | Js_error.Exn _) -> None
  ;;
end

let response text : Message_t.http_response option =
  read text (fun value ->
    match list Fun.id value with
    | [ name; value ] ->
      (match string name with
       | "Lobbies" -> `Lobbies (list lobby value)
       | "GameCreated" -> `GameCreated (int value)
       | "HttpError" -> `HttpError (string value)
       | _ -> raise Unexpected)
    | _ -> raise Unexpected)
;;

(** The address of the first server in servers.json. *)
let first_server text =
  Option.join
    (read text (fun value ->
       match list (fun server -> string (get server "url")) (get value "servers") with
       | url :: _ -> Some url
       | [] -> None))
;;

(** The request for a new game. Pages all look the same, so the theme is not in it. *)
let to_create (config : Game_t.config) =
  let int value = Js.Unsafe.inject value
  and float value = Js.Unsafe.inject (Js.float value)
  and string value = Js.Unsafe.inject (Js.string value) in
  let map =
    match config.map with
    | `Rooms -> "Rooms"
    | `Maze -> "Maze"
    | `Cave -> "Cave"
    | `Warehouse -> "Warehouse"
    | `Open -> "Open"
    | `Mixed -> "Mixed"
  and repair =
    match config.repair with
    | `Wires -> "Wires"
    | `Breakers -> "Breakers"
  in
  let fields =
    [| ("human_view_radius", int config.human_view_radius);
       ("zombie_view_radius", int config.zombie_view_radius);
       ("width", int config.width);
       ("height", int config.height);
       ("max_player_count", int config.max_player_count);
       ("time_limit", int config.time_limit);
       ("tick_delta", float config.tick_delta);
       ("map", string map);
       ("staircases_per_floor", int config.staircases_per_floor);
       ("number_of_floor", int config.number_of_floor);
       ("window_probability", float config.window_probability);
       ("repair", string repair)
    |]
  in
  Js.to_string
    (Js._JSON##stringify (Js.array [| string "CreateGame"; Js.Unsafe.obj fields |]))
;;
