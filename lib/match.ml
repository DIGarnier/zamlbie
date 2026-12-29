(** A match: it runs a {!Lifecycle}, and is where this one meets clocks and players.

    It belongs to one worker, and its players' connections are fibers of the same domain.
    A transition never waits for anything, so no other fiber can see one half done, and
    players join and leave with a plain function call. *)

open Eio.Std

(** What the scheduler is told of a match, each time it changes. *)
type status =
  | Waiting of { players : int }  (** For others, or for the next game to start. *)
  | Started
  | Ended

include (struct
  module Seat = struct
    type screen =
      | Waiting of Waiting.t
      | View of View.t
      | Game_over of Standing.t
      | Aborted

    type t =
      { id : int;
        mutable points : int;
        mutable move : Game.move or_null;
        mutable acts : bool;
        mutable panel : Panel.t or_null;
        (* With the position of the player, in a view of the game. *)
        screens : (screen * Level.pos or_null) Latest.t;
        mutable send_now : (View.Builder.t -> bool) or_null;
        (* Where the player was in the last view of the game that left for them, and not in
           those that they missed. *)
        mutable last_seen_from : Level.pos or_null;
        (* The player whose view they get: their own, until they escape. *)
        mutable eyes : int
      }

    let create id =
      { id;
        points = 0;
        move = Null;
        acts = false;
        panel = Null;
        screens = Latest.create ();
        send_now = Null;
        last_seen_from = Null;
        eyes = id
      }
    ;;

    let id t = t.id
    let move t move = t.move <- This move
    let act t = t.acts <- true
    let put t panel = t.panel <- This panel

    (* Keys pressed while waiting don't count. *)
    let forget_keys t =
      t.move <- Null;
      t.acts <- false;
      t.panel <- Null
    ;;

    let next_screen t =
      let screen, pos = Latest.await t.screens in
      t.last_seen_from <- pos;
      screen
    ;;

    let show t screen = Latest.put t.screens (screen, Null)

    let look_through t id =
      if t.eyes <> id
      then (
        t.eyes <- id;
        t.last_seen_from <- Null)
    ;;

    let set_send_now t send_now = t.send_now <- This send_now

    (* A view that is waiting to be taken must not be overtaken by a newer one. *)
    let show_drawn t builder ~pos =
      let is_sent =
        match t.send_now with
        | This send_now -> Latest.is_empty t.screens && send_now builder
        | Null -> false
      in
      if is_sent
      then t.last_seen_from <- This pos
      else Latest.put t.screens (View (View.Builder.finish builder), This pos)
    ;;

    let take_move t =
      match t.move with
      | Null -> None
      | This move ->
        t.move <- Null;
        Some move
    ;;

    let take_panel t =
      match t.panel with
      | Null -> None
      | This panel ->
        t.panel <- Null;
        Some panel
    ;;

    let take_act t =
      let acts = t.acts in
      t.acts <- false;
      acts
    ;;
  end

  type state =
    | State : _ Lifecycle.t -> state
    | Over

  type t =
    { rules : Rules.t;
      rng : Random.State.t;
      canvas : Game.canvas;
      notify : status -> unit;
      log : string -> unit;
      seats : (int, Seat.t) Hashtbl.t;
      mutable state : state;
      mutable next_seat : int;
      (* When a lobby is given up on, or starts without those who are not ready, unless
         something changes before. *)
      mutable deadline : Mtime.t option;
      mutable last_game : Game.t option;
      now : unit -> Mtime.t;
      (* It started, stopped, or has another deadline. *)
      changed : Eio.Condition.t
    }

  type refusal =
    | Already_started
    | Full
    | Finished

  let refusal_to_string = function
    | Already_started -> "Game already started!"
    | Full -> "Game is full!"
    | Finished -> "Game already finished!"
  ;;

  let after time span = Option.value (Mtime.add_span time span) ~default:time

  (* How long a lobby lasts that nobody is in, and players who don't start another game. *)
  let empty_lobby_span = Mtime.Span.(1 * min)
  let rest_span = Mtime.Span.(5 * min)

  (* How long those who are ready wait for the others. *)
  let patience (lobby : Lifecycle.lobby Lifecycle.t) =
    if lobby.round = 0 then Mtime.Span.(10 * s) else Mtime.Span.(20 * s)
  ;;

  let log t fmt = Printf.ksprintf t.log fmt
  let player_count t = Hashtbl.length t.seats

  let create ~clock ~canvas ~notify ~log rules =
    let now () = Eio.Time.Mono.now clock in
    { rules;
      rng = Random.State.make_self_init ();
      canvas;
      notify;
      log;
      seats = Hashtbl.create 8;
      state = State (Lifecycle.create rules);
      next_seat = 0;
      deadline = Some (after (now ()) empty_lobby_span);
      last_game = None;
      now;
      changed = Eio.Condition.create ()
    }
  ;;

  let finish t =
    match t.state with
    | Over -> ()
    | State { round; _ } ->
      t.state <- Over;
      log t "closed, rounds played: %d" round;
      Hashtbl.iter (fun _ seat -> Seat.show seat Aborted) t.seats;
      Eio.Condition.broadcast t.changed;
      t.notify Ended
  ;;

  let show_game t (game : Game.t) =
    let show id stage (player : Game.player) =
      match Hashtbl.find t.seats id with
      | exception Not_found -> ()
      | seat ->
        Seat.look_through seat player.id;
        Game.draw game t.canvas ~stage ~last_seen_from:seat.last_seen_from player;
        Seat.show_drawn seat t.canvas.builder ~pos:player.pos
    in
    List.iter (fun (player : Game.player) -> show player.id Playing player) game.players;
    if game.escaped <> []
    then
      Option.iter
        (fun player -> List.iter (fun id -> show id Watching player) game.escaped)
        (Game.to_watch game)
  ;;

  (* Those who came later have seen no game. *)
  let show_lobby t (lobby : Lifecycle.lobby Lifecycle.t) =
    let (Lobby { ready; resting }) = lobby.phase in
    let best =
      Hashtbl.fold (fun _ (seat : Seat.t) best -> Int.max best seat.points) t.seats 0
    in
    let starts_in =
      match t.deadline with
      | Some deadline when Lifecycle.can_start lobby ->
        let left = Mtime.span deadline (t.now ()) in
        Some (Float.to_int (Float.round (Mtime.Span.to_float_ns left /. 1e9)))
      | Some _ | None -> None
    in
    let show id =
      match Hashtbl.find t.seats id with
      | exception Not_found -> ()
      | seat ->
        let next : Waiting.t =
          { here = List.length ready + List.length resting;
            seats = (Rules.config t.rules).max_player_count;
            ready = List.length ready;
            is_ready = List.mem id ready;
            starts_in
          }
        in
        Seat.show
          seat
          (match t.last_game with
           | Some game when Game.has_played game id ->
             let result = Game.result game id in
             Game_over { result; round = lobby.round; points = seat.points; best; next }
           | Some _ | None -> Waiting next)
    in
    List.iter show (Lifecycle.players lobby)
  ;;

  let enter_lobby t (lobby : Lifecycle.lobby Lifecycle.t) =
    let could_start =
      match t.state with
      | State ({ phase = Lobby _; _ } as before) -> Lifecycle.can_start before
      | State { phase = Running _; _ } | Over -> false
    in
    t.state <- State lobby;
    let players = Lifecycle.players lobby in
    let from_now span = Some (after (t.now ()) span) in
    if Lifecycle.can_start lobby
    then (if not could_start then t.deadline <- from_now (patience lobby))
    else if lobby.round > 0
    then t.deadline <- from_now rest_span
    else t.deadline <- (if players = [] then from_now empty_lobby_span else None);
    show_lobby t lobby;
    Eio.Condition.broadcast t.changed;
    t.notify (Waiting { players = List.length players })
  ;;

  let start t (running : Lifecycle.running Lifecycle.t) =
    let (Running { game; here }) = running.phase in
    t.state <- State running;
    log t "round %d started with %d players" running.round (List.length here);
    Hashtbl.iter
      (fun id seat ->
        Seat.forget_keys seat;
        seat.last_seen_from <- Null;
        if not (List.mem id here) then Seat.show seat Aborted)
      t.seats;
    show_game t game;
    Eio.Condition.broadcast t.changed;
    t.notify Started
  ;;

  let end_game t (game : Game.t) (lobby : Lifecycle.lobby Lifecycle.t) =
    let { Game.escaped; infected; left_behind; _ } =
      Game.result game (List.hd (Lifecycle.players lobby))
    in
    log
      t
      "round %d over after %.0f s: %d escaped, %d infected, %d left behind, %d left to repair"
      lobby.round
      game.elapsed
      escaped
      infected
      left_behind
      game.still_needed;
    Hashtbl.iter
      (fun id (seat : Seat.t) ->
        seat.points <- seat.points + Game.points (Game.result game id))
      t.seats;
    t.last_game <- Some game;
    enter_lobby t lobby
  ;;

  let apply (type state) t (next : state Lifecycle.next) =
    match next with
    | Stay ({ phase = Lobby _; _ } as lobby) -> enter_lobby t lobby
    | Stay ({ phase = Running { game; _ }; _ } as running) ->
      t.state <- State running;
      show_game t game
    | Start running -> start t running
    | End (game, lobby) -> end_game t game lobby
    | Abandon -> finish t
  ;;

  let expire t =
    match t.state with
    | State ({ phase = Lobby _; round = 0; _ } as lobby) ->
      apply t (Lifecycle.expire lobby)
    | State _ | Over -> ()
  ;;

  let get_ready t (seat : Seat.t) =
    match t.state with
    | State ({ phase = Lobby { resting; _ }; _ } as lobby) when List.mem seat.id resting ->
      apply t (Lifecycle.get_ready ~rng:t.rng lobby seat.id)
    | State _ | Over -> ()
  ;;

  (* Ticks fall on whole multiples of this, common to all matches, so that a domain
     wakes up once for many matches instead of once for each. *)
  let grain = 5_000_000L (* 5 ms *)

  let on_grain time =
    let time = Mtime.to_uint64_ns time in
    let past_grain = Int64.rem time grain in
    if Int64.equal past_grain 0L
    then Mtime.of_uint64_ns time
    else Mtime.of_uint64_ns (Int64.add time (Int64.sub grain past_grain))
  ;;

  (* Nobody minds if a match that is over stays around for this long. *)
  let short_wait = Mtime.Span.(100 * ms)

  (* Or until something changes. *)
  let sleep_until ~clock t time =
    Fiber.first
      (fun () -> Eio.Time.Mono.sleep_until clock time)
      (fun () -> Eio.Condition.await_no_mutex t.changed)
  ;;

  let rec wait_for_players ~clock t =
    match t.state with
    | State ({ phase = Lobby _; _ } as lobby) ->
      (match t.deadline with
       | None -> Eio.Condition.await_no_mutex t.changed
       | Some deadline when Mtime.is_later deadline ~than:(t.now ()) ->
         sleep_until ~clock t deadline
       | Some _ ->
         apply
           t
           (if Lifecycle.can_start lobby
            then Lifecycle.stop_waiting ~rng:t.rng lobby
            else Lifecycle.expire lobby));
      wait_for_players ~clock t
    | State { phase = Running _; _ } | Over -> ()
  ;;

  let play ~clock ~on_tick t =
    let config = Rules.config t.rules in
    let period = Mtime.Span.of_uint64_ns (Int64.of_float (config.tick_delta *. 1e9)) in
    let start = t.now () in
    let time_up = after start Mtime.Span.(config.time_limit * s) in
    let seconds_since time =
      Int64.to_float (Mtime.Span.to_uint64_ns (Mtime.span time (t.now ()))) /. 1e9
    in
    let ask default take id =
      match Hashtbl.find t.seats id with
      | seat -> take seat
      | exception Not_found -> default
    in
    let round =
      match t.state with
      | State { round; _ } -> round
      | Over -> 0
    in
    let rec loop next_tick =
      (* The last tick comes early if the time is up before. *)
      let tick_at =
        on_grain (if Mtime.is_earlier time_up ~than:next_tick then time_up else next_tick)
      in
      (* Not looking out for the end is much cheaper, which matters at each tick. *)
      if Mtime.is_later tick_at ~than:(after (t.now ()) short_wait)
      then sleep_until ~clock t tick_at
      else Eio.Time.Mono.sleep_until clock tick_at;
      match t.state with
      | State ({ phase = Running _; round = now; _ } as running) when now = round ->
        on_tick ~late:(seconds_since tick_at);
        apply
          t
          (Lifecycle.tick
             running
             ~moves:(ask None Seat.take_move)
             ~acts:(ask false Seat.take_act)
             ~panels:(ask None Seat.take_panel)
             ~elapsed:(seconds_since start));
        (* After falling behind, don't catch up. A match that is always late must also
           sleep, or the others on its domain would never run. *)
        let next_tick = after next_tick period
        and now = t.now () in
        loop (if Mtime.is_earlier next_tick ~than:now then after now period else next_tick)
      | State _ | Over -> ()
    in
    loop (after start period)
  ;;

  let run ~clock ~on_tick t =
    let rec go () =
      match t.state with
      | Over -> ()
      | State { phase = Lobby _; _ } ->
        wait_for_players ~clock t;
        go ()
      | State { phase = Running _; _ } ->
        play ~clock ~on_tick t;
        go ()
    in
    Fun.protect ~finally:(fun () -> finish t) go
  ;;

  let leave t (seat : Seat.t) =
    Hashtbl.remove t.seats seat.id;
    match t.state with
    | State lifecycle when List.mem seat.id (Lifecycle.players lifecycle) ->
      apply t (Lifecycle.leave ~rng:t.rng lifecycle seat.id)
    | State _ | Over -> ()
  ;;

  let with_seat t f =
    match t.state with
    | Over -> Error Finished
    | State { phase = Running _; _ } -> Error Already_started
    | State ({ phase = Lobby _; _ } as lobby) when Lifecycle.is_full lobby -> Error Full
    | State ({ phase = Lobby _; _ } as lobby) ->
      let seat = Seat.create t.next_seat in
      t.next_seat <- t.next_seat + 1;
      Fun.protect
        ~finally:(fun () -> leave t seat)
        (fun () ->
          Hashtbl.replace t.seats seat.id seat;
          log
            t
            "player %d joined, %d of %d are there"
            seat.id
            (player_count t)
            (Rules.config t.rules).max_player_count;
          apply t (Lifecycle.join ~rng:t.rng lobby seat.id);
          Ok (f seat))
  ;;
end :
sig
  module Seat : sig
    type t

    (** What the match shows a player. *)
    type screen =
      | Waiting of Waiting.t  (** Until the first game that they play. *)
      | View of View.t
      | Game_over of Standing.t  (** Until the next game. *)
      | Aborted  (** Final: the match ended, or the others play without them. *)

    (** Counts the players of a match. *)
    val id : t -> int

    (** Only the last move made during a tick counts. *)
    val move : t -> Game.move -> unit

    (** At the next tick. *)
    val act : t -> unit

    (** How the panel in front of them is, from the next tick on. *)
    val put : t -> Panel.t -> unit

    (** Waits for something new to show. A player too slow to see every view
        misses the older ones, but never the final screen. *)
    val next_screen : t -> screen

    (** Provides a shortcut for views, for when there is nothing for {!next_screen} to
        return. It must not wait, and tells whether it has sent the view. *)
    val set_send_now : t -> (View.Builder.t -> bool) -> unit
  end

  type t

  type refusal =
    | Already_started
    | Full
    | Finished

  val refusal_to_string : refusal -> string

  (** A match waiting for players. It must then be {!run}. [log] is told, in words, when
      players join, and when a game starts or ends. *)
  val create
    :  clock:_ Eio.Time.Mono.t
    -> canvas:Game.canvas
    -> notify:(status -> unit)
    -> log:(string -> unit)
    -> Rules.t
    -> t

  (** Adds something to the log of the match. *)
  val log : t -> ('a, unit, string, unit) format4 -> 'a

  val player_count : t -> int

  (** Runs one game after the other, until no player is left or they stay for 5 minutes
      without playing; a lobby that stays empty for a minute is abandoned. Whatever
      happens, every player is then told. [on_tick] is told by how many seconds each tick
      was late. *)
  val run : clock:_ Eio.Time.Mono.t -> on_tick:(late:float -> unit) -> t -> unit

  (** Ends the match, if it is a lobby with nobody in it. Otherwise notifies of its status
      again. *)
  val expire : t -> unit

  (** Someone is ready for the next game. It starts when everyone is, or some seconds after
      enough of them are. The first one also starts when no seat is left. *)
  val get_ready : t -> Seat.t -> unit

  (** [with_seat t f] joins the match and calls [f] with the seat obtained. The seat is
      given up when [f] returns, raises or is cancelled. *)
  val with_seat : t -> (Seat.t -> 'a) -> ('a, refusal) result
end)
