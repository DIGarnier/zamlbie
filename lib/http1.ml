(** HTTP, as both sides of the server speak it. A connection serves a single request, as
    the first is what decides which domain the connection is for. *)

let reply reqd status response =
  let body = Message.string_of_http_response response in
  let headers =
    Httpun.Headers.of_list
      [ ("content-type", "application/json");
        ("content-length", string_of_int (String.length body));
        ("connection", "close")
      ]
  in
  (* HEAD asks for what GET would answer, without the body. *)
  let body =
    match (Httpun.Reqd.request reqd).meth with
    | `HEAD -> ""
    | _ -> body
  in
  Httpun.Reqd.respond_with_string reqd (Httpun.Response.create ~headers status) body
;;

open struct
  let error_handler ?request:_ error start_response =
    let message =
      match error with
      | `Exn exn -> Printexc.to_string exn
      | (#Httpun.Status.client_error | #Httpun.Status.server_error) as status ->
        Httpun.Status.to_string status
    in
    let body = start_response Httpun.Headers.empty in
    Httpun.Body.Writer.write_string body message;
    Httpun.Body.Writer.close body
  ;;
end

(** Serves a connection until it ends. *)
let serve ~sw ~request_handler socket =
  (* Asked for, but only to be given back to the handlers. *)
  let client_address = `Unix "" in
  Httpun_eio.Server.create_connection_handler
    ~request_handler:(fun _ -> request_handler)
    ~error_handler:(fun _ -> error_handler)
    ~sw
    client_address
    socket
;;
