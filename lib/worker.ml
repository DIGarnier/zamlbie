(** A domain that runs matches and serves their players. It does as it is told by the
    front, and knows nothing of the other workers.

    A match and the connections of its players are on the same domain, as an update that
    has to wake another one up costs more than all the rest. *)

open Eio.Std

(** What the scheduler wants from a worker. *)
type control =
  | Host of
      { game : int;
        rules : Rules.t
      }
  | Give_up of { game : int }  (** Ends the match if nobody is in it. *)
  | Stop  (** Whoever is still connected is disconnected. *)

type order =
  | Control of control @@ aliased
  | Player of
      { game : int;
        socket : Socket.t
      }  (** A connection that asks to join. *)

(** Whether it keeps up with its matches. *)
type health =
  | Fine
  | Strained

type report =
  | Game of
      { game : int;
        status : Match.status
      }
  | Health of health
  | Idle  (** It has had no match for a while. *)

open struct
  (* How late ticks were on average, in seconds, for a worker to change health. The gap
     between the two keeps it from changing its mind all the time. *)
  let strained_from = 0.02
  let fine_from = 0.005

  type pulse =
    { mutable ticks : int;
      mutable lateness : float
    }

  let take_health pulse previous =
    let average = if pulse.ticks = 0 then 0. else pulse.lateness /. float pulse.ticks in
    pulse.ticks <- 0;
    pulse.lateness <- 0.;
    if average >= strained_from
    then Strained
    else if average <= fine_from
    then Fine
    else previous
  ;;

  (* What is written to the log every so many seconds, and when the last match ends. *)
  let summary_period = 300.

  type summary =
    { since : Mtime.t;
      mutable matches : int;  (* At most, as the players. *)
      mutable players : int;
      mutable all_ticks : int;
      mutable total : float;
      mutable worst : float
    }

  let new_summary since =
    { since; matches = 0; players = 0; all_ticks = 0; total = 0.; worst = 0. }
  ;;

  (* Of all the server, if the system tells. *)
  let megabytes_used () =
    match In_channel.with_open_bin "/proc/self/status" In_channel.input_all with
    | exception Sys_error _ -> None
    | status ->
      List.find_map
        (fun line ->
          try Scanf.sscanf line "VmRSS: %d kB" (fun size -> Some (size / 1024)) with
          | Scanf.Scan_failure _ | Failure _ | End_of_file -> None)
        (String.split_on_char '\n' status)
  ;;

  let print_summary ~id ~seconds { matches; players; all_ticks; total; worst; since = _ } =
    let memory =
      match megabytes_used () with
      | None -> ""
      | Some size -> Printf.sprintf ", %d MB of memory" size
    in
    Log.info
      "worker %d, last %.0f s: up to %d game(s) and %d player(s), %d ticks, late by %.1f ms \
       on average and %.0f ms at most%s"
      id
      seconds
      matches
      players
      all_ticks
      (1000. *. total /. float all_ticks)
      (1000. *. worst)
      memory
  ;;
end

(** Carries out [orders] until told to stop. It reports being idle after [linger] seconds
    without a match. [id] is for the log. *)
let run ~clock ~linger ~id ~orders ~report =
  let matches : (int, Match.t) Hashtbl.t = Hashtbl.create 64 in
  let canvas = Game.canvas () in
  let pulse = { ticks = 0; lateness = 0. } in
  let summary = ref (new_summary (Eio.Time.Mono.now clock)) in
  let on_tick ~late =
    pulse.ticks <- pulse.ticks + 1;
    pulse.lateness <- pulse.lateness +. late;
    let summary = !summary in
    summary.all_ticks <- summary.all_ticks + 1;
    summary.total <- summary.total +. late;
    summary.worst <- Float.max summary.worst late
  in
  let summarize () =
    let now = Eio.Time.Mono.now clock in
    let { since; all_ticks; _ } = !summary in
    let seconds = Mtime.Span.to_float_ns (Mtime.span since now) /. 1e9 in
    let current = Hashtbl.length matches in
    if all_ticks > 0 && (current = 0 || seconds >= summary_period)
    then (
      print_summary ~id ~seconds !summary;
      summary := new_summary now)
    (* It starts with the first tick. *)
    else if all_ticks = 0
    then summary := new_summary now;
    let summary = !summary in
    let players = Hashtbl.fold (fun _ t count -> count + Match.player_count t) matches 0 in
    summary.matches <- Int.max summary.matches current;
    summary.players <- Int.max summary.players players
  in
  let hosted = ref 0 in
  let watch () =
    let period = Float.min 1. linger in
    (* [idle_for] counts periods. It starts over whenever a match came in between. *)
    let rec loop health idle_for hosted_before =
      Eio.Time.Mono.sleep clock period;
      let now = take_health pulse health in
      if now <> health then report (Health now);
      summarize ();
      let is_idle = Hashtbl.length matches = 0 && !hosted = hosted_before in
      let idle_for = if is_idle then idle_for + 1 else 0 in
      let is_enough = float idle_for *. period >= linger in
      if is_enough then report Idle;
      loop now (if is_enough then 0 else idle_for) !hosted
    in
    loop Fine 0 0
  in
  Switch.run (fun sw ->
    (* Only daemons, so that they all end with the worker. *)
    let start what job =
      Fiber.fork_daemon ~sw (fun () ->
        (try job () with
         | Eio.Cancel.Cancelled _ as exn -> raise exn
         (* The log already tells when it was a player. *)
         | Session.Unresponsive -> ()
         | exn -> Log.crash what exn);
        `Stop_daemon)
    in
    let host game rules =
      incr hosted;
      let notify (status : Match.status) =
        (match status with
         | Ended -> Hashtbl.remove matches game
         | Waiting _ | Started -> ());
        report (Game { game; status })
      in
      let log = Log.info "game %d: %s" game in
      let game_match = Match.create ~clock ~canvas ~notify ~log rules in
      Hashtbl.replace matches game game_match;
      start "match" (fun () -> Match.run ~clock ~on_tick game_match)
    in
    start "worker" watch;
    let rec obey () =
      match Mailbox.receive orders with
      | Control (Host { game; rules }) ->
        host game rules;
        go_on ()
      | Control (Give_up { game }) ->
        Option.iter Match.expire (Hashtbl.find_opt matches game);
        go_on ()
      | Control Stop -> ()
      | Player { game; socket } ->
        let connection = Socket.attach ~sw socket in
        start "connection" (fun () ->
          Fun.protect
            ~finally:(fun () -> Eio.Flow.close connection)
            (fun () -> Session.run ~clock (Hashtbl.find_opt matches game) connection));
        go_on ()
    (* However many orders there are, matches must go on. *)
    and go_on () =
      Fiber.yield ();
      obey ()
    in
    obey ())
;;
