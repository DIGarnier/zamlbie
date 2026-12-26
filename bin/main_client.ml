open Zamlbie

let run () =
  let args = Client_arg.parse_args () in
  Eio_main.run
  @@ fun env ->
  Eio.Switch.run
  @@ fun sw ->
  let find_server () = Discovery.server_url ~env ~given:args.server_url in
  match args.command with
  | Client_arg.Join id -> Client.join_game ~env ~sw ~server_url:(find_server ()) id
  | Client_arg.Test config -> Client.offline_game ~env config
  | Client_arg.List -> Client.list_lobbies ~env ~server_url:(find_server ()) ()
  | Client_arg.Create config ->
    let server_url = find_server () in
    (match Client.create_game ~env ~server_url config with
     | Ok game_id -> Client.join_game ~env ~sw ~server_url game_id
     | Error err -> failwith (Httpc.Raw_client.show_error err))
;;

let () =
  try run () with
  | exn ->
    prerr_endline ("Error: " ^ Client.explain exn);
    exit 1
;;
