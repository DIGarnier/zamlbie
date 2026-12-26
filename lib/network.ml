module HttpClient = Httpc.Client.Make (struct
    type request = Message.http_request
    type response = Message.http_response

    let serialize_request req = Message.string_of_http_request req
    let deserialize_response = Message.http_response_of_string
  end)
