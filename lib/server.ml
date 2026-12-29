(** The server: one {!Front} domain, and {!Worker} domains as games come. *)

open struct
  (* The updates per second one worker sends before another one is started: a quarter of
     what it can do on a fast machine, as games that share one must also not wait for
     each other. *)
  let enough_load = 20_000
  let max_games = 2000
end

(** Runs the server, forever. *)
let run () =
  (* As process 1 of a container, the default action of these would be ignored. *)
  let stop _ =
    Log.info "Stopping, as asked";
    Unix._exit 0
  in
  List.iter
    (fun signal -> Sys.Safe.set_signal signal (Signal_handle stop))
    [ Sys.sigterm; Sys.sigint ];
  let port = Config.get_server_port () in
  let interface = Config.get_server_interface () in
  let workers = Config.get_worker_count () in
  Eio_main.run
  @@ fun env ->
  Eio.Switch.run
  @@ fun sw ->
  Log.info "Starting server on %s:%d (up to %d worker(s))" interface port workers;
  let listen_address =
    `Tcp (Eio_unix.Net.Ipaddr.of_unix (Unix.inet_addr_of_string interface), port)
  in
  Eio.Net.listen ~reuse_addr:true ~backlog:64 ~sw (Eio.Stdenv.net env) listen_address
  |> Front.run
       ~sw
       ~clock:(Eio.Stdenv.mono_clock env)
       ~domain_mgr:(Eio.Stdenv.domain_mgr env)
       ~workers
       ~enough:enough_load
       ~max_games
;;
