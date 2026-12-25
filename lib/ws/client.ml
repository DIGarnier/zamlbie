open Eio.Std

open struct
  let max_message_size = 16 * 1024 * 1024
  let sha1 s = Digestif.SHA1.(digest_string s |> to_raw_string)
  let random_nonce () = String.init 16 (fun _ -> Char.chr (Random.int 256))

  let show_error : Httpun_ws.Client_connection.error -> string = function
    | `Handshake_failure (response, _body) ->
      Format.asprintf "handshake failure: %a" Httpun.Response.pp_hum response
    | `Malformed_response reason -> "malformed response: " ^ reason
    | `Invalid_response_body_length _ -> "invalid response body length"
    | `Exn exn -> Printexc.to_string exn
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
    let address =
      match addresses with
      | address :: _ -> address
      | [] -> failwith (Printf.sprintf "cannot resolve %s:%d" host port)
    in
    let socket = Eio.Net.connect ~sw net address in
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
    let error_handler error =
      if Promise.is_resolved connected
      then Frames.close frames
      else Promise.resolve resolve_connected (Error (show_error error))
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
      if not (Promise.is_resolved connected)
      then Promise.resolve resolve_connected (Error "connection closed by the server");
      `Stop_daemon);
    match Promise.await connected with
    | Ok wsd -> { wsd; frames; runtime }
    | Error reason -> failwith ("websocket connection failed: " ^ reason)
  ;;

  let receive t = Frames.next t.frames
  let send t message = Frames.send t.wsd message

  let close t =
    Frames.send_close t.wsd;
    ignore (Gluten_eio_flow.Client.shutdown t.runtime : unit Promise.t)
  ;;
end :
sig
  type t

  (** Connect to a [ws://] or [wss://] (also accepts [http(s)://]) endpoint and
      perform the websocket handshake. The connection lives until [sw] is
      released. Raises [Failure] if the endpoint cannot be reached or rejects
      the handshake. *)
  val connect : sw:Eio.Switch.t -> env:Eio_unix.Stdenv.base -> Uri.t -> t

  (** Waits for the next complete message. Must not be called again after
      [Closed]. *)
  val receive : t -> Frames.incoming

  (** Does nothing if the connection is closing. *)
  val send : t -> string -> unit

  val close : t -> unit
end)
