(** The server. It is the first one in servers.json if there is such a file next to the page,
    which is then on a site of its own. Otherwise the page comes from the server. *)

open Js_of_ocaml

open struct
  let window = Dom_html.window

  let own_address () =
    let location = window##.location in
    Js.to_string location##.protocol ^ "//" ^ Js.to_string location##.host
  ;;

  (* Without a slash at the end. *)
  let address = ref ""

  let version_header = Js.string "zamlbie-protocol"

  (* What to tell the player if the server and the page don't understand each other. *)
  let disagreement request =
    let version =
      Option.bind
        (Js.Opt.to_option (request##getResponseHeader version_header))
        (fun version -> int_of_string_opt (Js.to_string version))
    in
    match version with
    | Some version when version > Protocol.version ->
      Some "There is a new version of the game: reload the page."
    | Some version when version < Protocol.version ->
      Some "The server is being updated. Wait a few minutes."
    | Some _ | None -> None
  ;;

  (* The answer to a request, or what to tell the player. *)
  let ask meth path ?body read (answer : (_, string) result -> unit) =
    let request = XmlHttpRequest.create () in
    request##_open (Js.string meth) (Js.string (!address ^ path)) Js._true;
    let finish () =
      let text =
        Js.Opt.case request##.responseText (fun () -> "") Js.to_string
      in
      answer
        (match (disagreement request, Message.http_response_of_string text) with
         | Some reason, _ | None, `HttpError reason -> Error reason
         | None, response ->
           Option.to_result (read response) ~none:"The server said something unexpected."
         | exception _ -> Error "The server does not answer.")
    in
    request##.onloadend := Dom.handler (fun _ -> finish (); Js._true);
    request##send (Js.Opt.map (Js.Opt.option body) Js.string)
  ;;
end

(** To call before all that follows, and to wait for. *)
let find ready =
  let request = XmlHttpRequest.create () in
  request##_open (Js.string "GET") (Js.string "servers.json") Js._true;
  let finish () =
    let text = Js.Opt.case request##.responseText (fun () -> "") Js.to_string in
    (address
     := match (Servers_j.server_list_of_string text).servers with
        | { url; _ } :: _ when request##.status = 200 && String.starts_with ~prefix:"http" url
          ->
          if String.ends_with ~suffix:"/" url
          then String.sub url 0 (String.length url - 1)
          else url
        | _ -> own_address ()
        | exception _ -> own_address ());
    ready ()
  in
  request##.onloadend := Dom.handler (fun _ -> finish (); Js._true);
  request##send Js.null
;;

let list_lobbies answer =
  ask
    "GET"
    "/lobbies"
    (function
      | `Lobbies lobbies -> Some lobbies
      | _ -> None)
    answer
;;

let create_game config answer =
  ask
    "POST"
    "/create_game"
    ~body:(Message.string_of_http_request (`CreateGame config))
    (function
      | `GameCreated id -> Some id
      | _ -> None)
    answer
;;

(** A game that a player is in, or is about to be. *)
module Seat : sig
  type t

  type ending =
    | Refused of string  (** The player never got in. *)
    | Left_out  (** Between two games: the others play without them, or nobody did. *)
    | Lost of string

  (** Nothing is called again after [on_end]. *)
  val join
    :  int
    -> on_event:(Protocol.playing Protocol.event -> unit)
    -> on_end:(ending -> unit)
    -> t

  val send : t -> Protocol.command -> unit

  (** [on_end] is not called. *)
  val leave : t -> unit
end = struct
  type t =
    { socket : WebSockets.webSocket Js.t;
      mutable is_over : bool
    }

  type ending =
    | Refused of string
    | Left_out
    | Lost of string

  type state =
    | Joining
    | Playing
    | Between_games

  let leave t =
    if not t.is_over
    then (
      t.is_over <- true;
      t.socket##close)
  ;;

  let join id ~on_event ~on_end =
    (* From http to ws, and from https to wss. *)
    let rest = String.sub !address 4 (String.length !address - 4) in
    let url = Printf.sprintf "ws%s/join/%d" rest id in
    let socket = new%js WebSockets.webSocket (Js.string url) in
    socket##.binaryType := Js.string "arraybuffer";
    let t = { socket; is_over = false }
    and state = ref Joining in
    let finish ending =
      if not t.is_over
      then (
        leave t;
        on_end ending)
    in
    let receive message =
      match !state with
      | Joining ->
        (match Protocol.decode Joining message with
         | Ok (Joined _) -> state := Playing
         | Ok (Rejected reason) -> finish (Refused reason)
         | Error reason -> finish (Lost ("The server sent something wrong: " ^ reason)))
      | Playing | Between_games ->
        (match Protocol.decode Playing message with
         | Ok event ->
           (state
            := match event with
               | Waiting _ | Update _ -> Playing
               | Game_over _ -> Between_games);
           on_event event
         | Error reason -> finish (Lost ("The server sent something wrong: " ^ reason)))
    in
    socket##.onmessage
    := Dom.handler (fun event ->
      if not t.is_over
      then receive (Typed_array.String.of_arrayBuffer event##.data_buffer);
      Js._true);
    socket##.onclose
    := Dom.handler (fun _ ->
      finish
        (match !state with
         | Joining -> Refused "This game has already started, or is over."
         | Playing -> Lost "The connection to the server was lost."
         | Between_games -> Left_out);
      Js._true);
    t
  ;;

  let send t command =
    if (not t.is_over) && t.socket##.readyState = OPEN
    then t.socket##send (Js.string (Protocol.encode_command command))
  ;;
end
