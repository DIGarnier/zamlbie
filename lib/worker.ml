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
end

(** Carries out [orders] until told to stop. It reports being idle after [linger] seconds
    without a match. *)
let run ~clock ~linger ~orders ~report =
  let matches : (int, Match.t) Hashtbl.t = Hashtbl.create 64 in
  let canvas = Game.canvas () in
  let pulse = { ticks = 0; lateness = 0. } in
  let on_tick ~late =
    pulse.ticks <- pulse.ticks + 1;
    pulse.lateness <- pulse.lateness +. late
  in
  let hosted = ref 0 in
  let watch () =
    let period = Float.min 1. linger in
    (* [idle_for] counts periods. It starts over whenever a match came in between. *)
    let rec loop health idle_for hosted_before =
      Eio.Time.Mono.sleep clock period;
      let now = take_health pulse health in
      if now <> health then report (Health now);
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
      let game_match = Match.create ~clock ~canvas ~notify rules in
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
