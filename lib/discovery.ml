(** Finds the server to play on, when the player doesn't say which.

    The address is in servers.json, at the root of the repository: the client reads it
    there each time, so that the server can move without anyone needing a new client. If
    it can't, it uses the last one it got, then the address it was built with. *)

open struct
  let default_list_url =
    "https://raw.githubusercontent.com/DIGarnier/zamlbie/main/servers.json"
  ;;

  let list_url () =
    Option.value (Sys.getenv_opt "ZAMLBIE_SERVER_LIST") ~default:default_list_url
  ;;

  (* Not finding GitHub must not keep the player waiting for long. *)
  let timeout = 5.

  let parse text =
    match Servers_j.server_list_of_string text with
    | servers -> Some servers
    | exception (Yojson.Json_error _ | Atdgen_runtime.Oj_run.Error _ | Failure _) -> None
  ;;

  let cache_file () =
    let directory =
      match (Sys.getenv_opt "XDG_CACHE_HOME", Sys.getenv_opt "HOME") with
      | Some cache, _ when cache <> "" -> Some cache
      | _, Some home when home <> "" -> Some (Filename.concat home ".cache")
      | _ -> None
    in
    Option.map (fun cache -> Filename.concat cache "zamlbie-servers.json") directory
  ;;

  let read_cache () =
    match Option.map (fun file -> In_channel.(with_open_bin file input_all)) (cache_file ()) with
    | text -> Option.bind text parse
    | exception Sys_error _ -> None
  ;;

  (* Playing doesn't depend on it, so it may fail. Renaming makes sure that nobody reads
     half a file. *)
  let write_cache text =
    try
      Option.iter
        (fun file ->
          let directory = Filename.dirname file in
          if not (Sys.file_exists directory) then Sys.mkdir directory 0o755;
          let temporary = Filename.temp_file ~temp_dir:directory "zamlbie" ".json" in
          Out_channel.(with_open_bin temporary (fun out -> output_string out text));
          Sys.rename temporary file)
        (cache_file ())
    with
    | Sys_error _ -> ()
  ;;

  let fetch ~env =
    match Httpc.Raw_client.get ~env ~timeout (list_url ()) with
    | Error _ -> None
    | Ok text ->
      let servers = parse text in
      if Option.is_some servers then write_cache text;
      servers
  ;;
end

(** What to do with an up to date list. An error is a reason, in words fit for the
    player. *)
let choose ({ protocol; servers } : Servers_t.server_list) =
  if protocol > Protocol.version
  then
    Error
      "this version of the game is too old to play online. Get the latest one, with git \
       pull for example"
  else if protocol < Protocol.version
  then
    Error
      "the server doesn't have this version of the game yet. Try again in a few minutes, or \
       choose another one with --server-url"
  else (
    match servers with
    | [] -> Error "there is no server to play on at the moment"
    | { url; _ } :: _ -> Ok url)
;;

(** The address of the server, [given] by the player or else found. *)
let server_url ~env ~given =
  match Config.given_server_url given with
  | Some url -> url
  | None ->
    (match fetch ~env with
     | Some servers ->
       (match choose servers with
        | Ok url -> url
        | Error reason -> failwith reason)
     | None ->
       (* What an old list says about versions means nothing. *)
       (match Option.map choose (read_cache ()) with
        | Some (Ok url) -> url
        | Some (Error _) | None -> Config.default_server_url))
;;
