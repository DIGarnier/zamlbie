open Eio.Std

(** The server answered with something else than a websocket. *)
exception
  Refused of
    { status : int;
      body : string
    }

open struct
  let max_message_size = 16 * 1024 * 1024
  let sha1 s = Digestif.SHA1.(digest_string s |> to_raw_string)
  let random_nonce () =
    Random.self_init ();
    String.init 16 (fun _ -> Char.chr (Random.int 256))

  let failed reason = Failure ("websocket connection failed: " ^ reason)

  (* Passes the start of the body to [continue], once it is complete. *)
  let read_body body continue =
    let max_size = 1000 in
    let buffer = Buffer.create 64 in
    let rec read () =
      Httpun.Body.Reader.schedule_read
        body
        ~on_eof:(fun () -> continue (Buffer.contents buffer))
        ~on_read:(fun data ~off ~len ->
          let len = Int.min len (max_size - Buffer.length buffer) in
          Buffer.add_string buffer (Bigstringaf.substring data ~off ~len);
          read ())
    in
    read ()
  ;;

  let endpoint_of_uri uri =
    let scheme = Uri.scheme uri |> Option.value ~default:"ws" in
    let tls =
      match scheme with
      | "wss" | "https" -> true
      | _ -> false
    in
    let host =
      match Uri.host uri with
      | Some host -> host
      | None -> invalid_arg "websocket url without host"
    in
    let port = Uri.port uri |> Option.value ~default:(if tls then 443 else 80) in
    let resource =
      match Uri.path_and_query uri with
      | "" -> "/"
      | resource -> resource
    in
    (tls, host, port, resource)
  ;;

  let connect_flow ~sw ~net ~tls ~host ~port =
    let addresses = Eio.Net.getaddrinfo_stream net host ~service:(string_of_int port) in
    let rec first_reachable = function
      | [] -> failwith (Printf.sprintf "cannot resolve %s:%d" host port)
      | [ address ] -> Eio.Net.connect ~sw net address
      | address :: rest ->
        (try Eio.Net.connect ~sw net address with
         | Eio.Io _ -> first_reachable rest)
    in
    let socket = first_reachable addresses in
    Eio.Net.setsockopt socket Eio.Net.Sockopt.TCP_NODELAY true;
    if tls
    then
      (Net_support.wrap_tls
         ~host
         (socket :> [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] r)
        :> [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] r)
    else (socket :> [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] r)
  ;;
end

include (struct
  type t =
    { wsd : Httpun_ws.Wsd.t;
      frames : Frames.t;
      runtime : Gluten_eio_flow.Client.t
    }

  let connect ~sw ~env uri =
    let net = Eio.Stdenv.net env in
    let tls, host, port, resource = endpoint_of_uri uri in
    let flow = connect_flow ~sw ~net ~tls ~host ~port in
    let frames = Frames.create ~max_message_size in
    let connected, resolve_connected = Promise.create () in
    let websocket_handler wsd =
      Promise.resolve resolve_connected (Ok wsd);
      Frames.handlers frames wsd
    in
    let fail exn =
      if not (Promise.is_resolved connected)
      then Promise.resolve resolve_connected (Error exn)
    in
    let error_handler : Httpun_ws.Client_connection.error -> unit =
      fun error ->
      if Promise.is_resolved connected
      then Frames.close frames
      else (
        match error with
        | `Handshake_failure (response, body) ->
          read_body body (fun body ->
            fail (Refused { status = Httpun.Status.to_code response.status; body }))
        | `Malformed_response reason -> fail (failed ("malformed response: " ^ reason))
        | `Invalid_response_body_length _ -> fail (failed "invalid response body length")
        | `Exn exn -> fail (failed (Printexc.to_string exn)))
    in
    let connection =
      Httpun_ws.Client_connection.connect
        ~nonce:(random_nonce ())
        ~headers:(Httpun.Headers.of_list [ ("host", host ^ ":" ^ string_of_int port) ])
        ~sha1
        ~error_handler
        ~websocket_handler
        resource
    in
    let runtime =
      Gluten_eio_flow.Client.create
        ~sw
        ~read_buffer_size:0x1000
        ~protocol:(module Httpun_ws.Client_connection)
        connection
        flow
    in
    Fiber.fork_daemon ~sw (fun () ->
      (* By now every message that arrived has been handled. *)
      Promise.await (Gluten_eio_flow.Client.finished runtime);
      Frames.close frames;
      fail (failed "connection closed by the server");
      `Stop_daemon);
    match Promise.await connected with
    | Ok wsd -> { wsd; frames; runtime }
    | Error exn -> raise exn
  ;;

  let receive t = Frames.next t.frames
  let send t message = Frames.send t.wsd message
  let check_alive t = Frames.check_alive t.frames t.wsd

  let close t =
    Frames.send_close t.wsd;
    ignore (Gluten_eio_flow.Client.shutdown t.runtime : unit Promise.t)
  ;;
end :
sig
  type t

  (** Connect to a [ws://] or [wss://] (also accepts [http(s)://]) endpoint and
      perform the websocket handshake. The connection lives until [sw] is
      released. Raises {!Refused} if the server doesn't want to, and [Failure] if it
      can't be reached or makes no sense. *)
  val connect : sw:Eio.Switch.t -> env:Eio_unix.Stdenv.base -> Uri.t -> t

  (** Waits for the next complete message. Must not be called again after
      [Closed]. *)
  val receive : t -> Frames.incoming

  (** Does nothing if the connection is closing. *)
  val send : t -> string -> unit

  (** Pings the server, and tells whether it has sent anything since the last call. *)
  val check_alive : t -> bool

  val close : t -> unit
end)
