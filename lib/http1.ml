(** HTTP, as both sides of the server speak it. A connection serves a single request, as
    the first is what decides which domain the connection is for. *)

let version_header = "zamlbie-protocol"

(** Pages on other sites may read the answer: there is nothing private in it. They must know
    whether the server is as recent as they are. *)
let reply reqd status response =
  let body = Message.string_of_http_response response in
  let headers =
    Httpun.Headers.of_list
      [ ("content-type", "application/json");
        ("content-length", string_of_int (String.length body));
        ("access-control-allow-origin", "*");
        ("access-control-expose-headers", version_header);
        (version_header, string_of_int Protocol.version);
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

(** The same for a file, which may already be compressed. Browsers ask each time whether they
    have the last one, so that they never keep an old client for a new server. *)
let reply_file reqd ~content_type ~is_compressed file =
  let request : Httpun.Request.t = Httpun.Reqd.request reqd in
  let tag = Printf.sprintf "\"%s\"" (Digest.to_hex (Digest.string file)) in
  let is_known =
    match Httpun.Headers.get request.headers "if-none-match" with
    (* Those between can make it weak. *)
    | Some known -> known = tag || known = "W/" ^ tag
    | None -> false
  in
  let reply status headers body =
    let headers =
      Httpun.Headers.of_list
        ([ ("cache-control", "no-cache"); ("etag", tag); ("connection", "close") ] @ headers)
    in
    Httpun.Reqd.respond_with_string reqd (Httpun.Response.create ~headers status) body
  in
  if is_known
  then reply `Not_modified [] ""
  else
    reply
      `OK
      ([ ("content-type", content_type);
         ("content-length", string_of_int (String.length file));
         ("x-content-type-options", "nosniff")
       ]
       @ if is_compressed then [ ("content-encoding", "gzip") ] else [])
      (if request.meth = `HEAD then "" else file)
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
