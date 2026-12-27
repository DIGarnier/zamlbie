(** Decides which worker runs which game, and how many workers there are.

    It has no I/O and shares nothing: a [t] is an immutable value, {!handle} is
    [portable], and what must be done about its decisions comes back as {!action}s. The
    front holds the only up-to-date [t], so there is no lock around the list of games.

    A worker is in one of three states:

    {v
      Stopped --(a game is placed on it)--> Running --(it is idle)--> Stopping --> Stopped
                                              ^                          |
                                              \--(a game came meanwhile)-/
    v}

    Every domain has to stop for each minor collection of any other, so one with little to
    do is a burden rather than a help. So games go to the first running worker that has
    room, another one is started when there is none, and it is stopped when it has had
    nothing to do for a while. *)

type refusal =
  | No_such_game
  | Already_started

type action =
  | Start of int  (** Starts this worker. *)
  | Tell of int * Worker.control
  | Discard_orders of int  (** It crashed, and nobody will carry them out. *)

(** How a worker's domain has ended. *)
type ending =
  | Finished  (** It was told to stop. *)
  | Crashed

(** What happens to the scheduler. The type of each event tells what the answer is. *)
type (_ : value_or_null) event =
  | Create_game : Rules.t -> int or_null event
  (** Places a new game. [Null] if there are too many. *)
  | Join : int -> (int, refusal) result event
  (** Tells the worker that a player who wants to join this game must be sent to. *)
  | List_lobbies : Game_t.lobby_list event
  | Report : int * Worker.report -> unit event
  | Exited : int * ending -> unit event

include (struct
  module Games = Map.MakePortable (struct
      type t = int

      let compare (a : int) b = Int.compare a b
    end)

  type phase =
    | Stopped
    | Running of Worker.health
    | Stopping

  type worker =
    { phase : phase;
      games : int;
      load : int  (** In updates per second. *)
    }

  type status =
    | Lobby of { players : int }
    | Giving_up  (** Told to end, if really nobody is in it. *)
    | Started

  type game =
    { worker : int;
      rules : Rules.t;
      status : status
    }

  type t =
    { workers : worker iarray;
      games : game Games.t;
      (* Those that are not [Giving_up]. *)
      open_games : int;
      next_game : int;
      enough : int;
      max_games : int
    }

  let create ~workers ~enough ~max_games =
    { workers = Iarray.init workers (fun _ -> { phase = Stopped; games = 0; load = 0 });
      games = Games.empty;
      open_games = 0;
      next_game = 0;
      enough;
      max_games
    }
  ;;

  let set_worker t id worker =
    let replace i other = if i = id then worker else other in
    { t with workers = Iarray.mapi replace t.workers }
  ;;

  let[@zero_alloc] rec first_with_room t ~load id =
    if id >= Iarray.length t.workers
    then -1
    else (
      let worker = Iarray.get t.workers id in
      match worker.phase with
      | Running Fine when worker.games = 0 || worker.load + load <= t.enough -> id
      | Running (Fine | Strained) | Stopped | Stopping -> first_with_room t ~load (id + 1))
  ;;

  let[@zero_alloc] rec first_stopped t id =
    if id >= Iarray.length t.workers
    then -1
    else (
      match (Iarray.get t.workers id).phase with
      | Stopped -> id
      | Running _ | Stopping -> first_stopped t (id + 1))
  ;;

  (* Strained workers come last, whatever their load. *)
  let[@zero_alloc] is_better a b =
    match (a.phase, b.phase) with
    | Running Strained, (Running Fine | Stopped | Stopping) -> false
    | (Running Fine | Stopped | Stopping), Running Strained -> true
    | Running Strained, Running Strained
    | (Running Fine | Stopped | Stopping), (Running Fine | Stopped | Stopping) ->
      a.load < b.load
  ;;

  let[@zero_alloc] rec best t id best_so_far =
    if id >= Iarray.length t.workers
    then best_so_far
    else (
      let is_best = is_better (Iarray.get t.workers id) (Iarray.get t.workers best_so_far) in
      best t (id + 1) (if is_best then id else best_so_far))
  ;;

  let[@zero_alloc] choose_worker t ~load =
    match first_with_room t ~load 0 with
    | -1 ->
      (match first_stopped t 0 with
       | -1 -> best t 1 0
       | id -> id)
    | id -> id
  ;;

  let place t rules =
    let load = Rules.load rules in
    let id = choose_worker t ~load in
    let worker = Iarray.get t.workers id in
    let game = t.next_game in
    let phase, start =
      match worker.phase with
      | Stopped -> (Running Fine, [ Start id ])
      (* It will find its orders when it starts again. *)
      | Running _ | Stopping -> (worker.phase, [])
    in
    let t =
      set_worker t id { phase; games = worker.games + 1; load = worker.load + load }
    in
    let t =
      { t with
        games = Games.add game { worker = id; rules; status = Lobby { players = 0 } } t.games;
        open_games = t.open_games + 1;
        next_game = game + 1
      }
    in
    #(This game, t, start @ [ Tell (id, Host { game; rules }) ])
  ;;

  let is_open = function
    | Lobby _ | Started -> 1
    | Giving_up -> 0
  ;;

  let set_status t id game status =
    { t with
      games = Games.add id { game with status } t.games;
      open_games = t.open_games - is_open game.status + is_open status
    }
  ;;

  let remove_game t id game =
    let worker = Iarray.get t.workers game.worker in
    let t =
      set_worker
        t
        game.worker
        { worker with
          games = worker.games - 1;
          load = worker.load - Rules.load game.rules
        }
    in
    { t with games = Games.remove id t.games; open_games = t.open_games - is_open game.status }
  ;;

  (* Identifiers grow, so the first is the oldest. *)
  let oldest_empty_lobby t =
    let rec find games =
      match games () with
      | Seq.Nil -> None
      | Cons ((id, ({ status = Lobby { players = 0 }; _ } as game)), _) -> Some (id, game)
      | Cons ((_, { status = Lobby _ | Giving_up | Started; _ }), games) -> find games
    in
    find (Games.to_seq t.games)
  ;;

  let create_game t rules =
    if t.open_games < t.max_games
    then place t rules
    else (
      match oldest_empty_lobby t with
      | None -> #(Null, t, [])
      | Some (id, game) ->
        let #(answer, t, actions) = place (set_status t id game Giving_up) rules in
        #(answer, t, Tell (game.worker, Give_up { game = id }) :: actions))
  ;;

  let join t id =
    match Games.find_opt id t.games with
    | None | Some { status = Giving_up; _ } -> Error No_such_game
    | Some { status = Started; _ } -> Error Already_started
    | Some { status = Lobby _; worker; _ } -> Ok worker
  ;;

  let lobbies t =
    let info id game acc =
      match game.status with
      | Giving_up | Started -> acc
      | Lobby { players } when players >= (Rules.config game.rules).max_player_count -> acc
      | Lobby { players } ->
        let config = Rules.config game.rules in
        { Game_t.game_id = id;
          current_players = players;
          max_players = config.max_player_count;
          config_preview =
            String.concat
              ""
              [ string_of_int config.width;
                "x";
                string_of_int config.height;
                ", ";
                string_of_int config.number_of_floor;
                " floors, ";
                (match config.repair with
                 | `Breakers -> "breakers"
                 | `Panels -> "panels")
              ]
        }
        :: acc
    in
    List.rev (Games.fold info t.games [])
  ;;

  let report t id (report : Worker.report) =
    let worker = Iarray.get t.workers id in
    match (report, worker.phase) with
    | Game { game = game_id; status }, _ ->
      (match Games.find_opt game_id t.games with
       (* Lost in a crash, just after this was sent. *)
       | None -> #((), t, [])
       | Some game ->
         let t =
           match status with
           | Waiting { players } -> set_status t game_id game (Lobby { players })
           | Started -> set_status t game_id game Started
           | Ended -> remove_game t game_id game
         in
         #((), t, []))
    | Health health, Running _ ->
      #((), set_worker t id { worker with phase = Running health }, [])
    | Idle, Running _ when worker.games = 0 ->
      #((), set_worker t id { worker with phase = Stopping }, [ Tell (id, Stop) ])
    (* A game is on its way to it. *)
    | Idle, Running _ | (Health _ | Idle), (Stopped | Stopping) -> #((), t, [])
  ;;

  let exited t id ending =
    let worker = Iarray.get t.workers id in
    match (ending, worker.phase) with
    | Finished, Stopping when worker.games > 0 ->
      #((), set_worker t id { worker with phase = Running Fine }, [ Start id ])
    | Finished, Stopping -> #((), set_worker t id { worker with phase = Stopped }, [])
    | (Finished | Crashed), Stopped -> #((), t, [])
    (* One that crashed while stopping may not have read the order to do so, which must not
       be left for the next. *)
    | Crashed, Stopping | (Finished | Crashed), Running _ ->
      let t =
        Games.fold
          (fun game_id game t -> if game.worker = id then remove_game t game_id game else t)
          t.games
          t
      in
      let t = set_worker t id { phase = Stopped; games = 0; load = 0 } in
      #((), t, [ Discard_orders id ])
  ;;

  let handle (type (answer : value_or_null)) t (event : answer event)
    : #(answer * t * action list)
    =
    match event with
    | Create_game rules -> create_game t rules
    | Join game -> #(join t game, t, [])
    | List_lobbies -> #(lobbies t, t, [])
    | Report (id, worker_report) -> report t id worker_report
    | Exited (id, ending) -> exited t id ending
  ;;
end :
sig
  type t

  (** Another worker is started when the others would have more than [enough] updates per
      second to send. *)
  val create : workers:int -> enough:int -> max_games:int -> t

  (** The answer to an event, the state after it, and what to do, in this order. If there
      are too many games, creating one gives up the oldest that nobody is in. *)
  val handle
    : ('answer : value_or_null).
    t -> 'answer event -> #('answer * t * action list)
  @@ portable
end)
