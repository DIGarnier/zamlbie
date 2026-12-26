(** A match: it runs a {!Lifecycle}, and is where this one meets clocks and players.

    It belongs to one worker, and its players' connections are fibers of the same domain.
    A transition never waits for anything, so no other fiber can see one half done, and
    players join and leave with a plain function call. *)

open Eio.Std

(** What the scheduler is told of a match, each time it changes. *)
type status =
  | Waiting of { players : int }
  | Started
  | Ended

include (struct
  module Seat = struct
    type screen =
      | View of View.t
      | Game_over of Game.result
      | Aborted

    type t =
      { id : int;
        mutable move : Game.move or_null;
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
        move = Null;
        screens = Latest.create ();
        send_now = Null;
        last_seen_from = Null;
        eyes = id
      }
    ;;

    let id t = t.id
    let move t move = t.move <- This move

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
  end

  type state =
    | State : _ Lifecycle.t -> state
    | Over

  type t =
    { rules : Rules.t;
      rng : Random.State.t;
      canvas : Game.canvas;
      notify : status -> unit;
      seats : (int, Seat.t) Hashtbl.t;
      mutable state : state;
      mutable next_seat : int;
      (* When the last player left the lobby. *)
      mutable empty_since : Mtime.t;
      now : unit -> Mtime.t;
      (* Resolved when it stops being a lobby, and when it ends. *)
      left_lobby : unit Promise.t * unit Promise.u;
      over : unit Promise.t * unit Promise.u
    }

  type refusal =
    | Already_started
    | Finished

  let refusal_to_string = function
    | Already_started -> "Game already started!"
    | Finished -> "Game already finished!"
  ;;

  let create ~clock ~canvas ~notify rules =
    let now () = Eio.Time.Mono.now clock in
    { rules;
      rng = Random.State.make_self_init ();
      canvas;
      notify;
      seats = Hashtbl.create 8;
      state = State (Lifecycle.create rules);
      next_seat = 0;
      empty_since = now ();
      now;
      left_lobby = Promise.create ();
      over = Promise.create ()
    }
  ;;

  let resolve (promise, resolver) =
    if not (Promise.is_resolved promise) then Promise.resolve resolver ()
  ;;

  (* [last_screen] is for the player with this id. *)
  let finish t last_screen =
    match t.state with
    | Over -> ()
    | State _ ->
      t.state <- Over;
      Hashtbl.iter (fun id seat -> Seat.show seat (last_screen id)) t.seats;
      resolve t.left_lobby;
      resolve t.over;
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

  let enter (type state) t (lifecycle : state Lifecycle.t) =
    t.state <- State lifecycle;
    match lifecycle.phase with
    | Lobby players ->
      if players = [] then t.empty_since <- t.now ();
      t.notify (Waiting { players = List.length players })
    | Running game -> show_game t game
  ;;

  let apply (type state) t (next : state Lifecycle.next) =
    match next with
    | Stay lifecycle -> enter t lifecycle
    | Start lifecycle ->
      (* Keys pressed while waiting don't count. *)
      Hashtbl.iter (fun _ (seat : Seat.t) -> seat.move <- Null) t.seats;
      enter t lifecycle;
      resolve t.left_lobby;
      t.notify Started
    | End game -> finish t (fun id -> Seat.Game_over (Game.result game id))
    | Abandon -> finish t (fun _ -> Aborted)
  ;;

  let expire t =
    match t.state with
    | State ({ phase = Lobby _; _ } as lobby) -> apply t (Lifecycle.expire lobby)
    | State { phase = Running _; _ } | Over -> ()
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

  let after time span = Option.value (Mtime.add_span time span) ~default:time

  (* Nobody minds if a match that is over stays around for this long. *)
  let short_wait = Mtime.Span.(100 * ms)
  let empty_lobby_span = Mtime.Span.(1 * min)

  let sleep_until ~clock time ~unless =
    Fiber.first
      (fun () -> Eio.Time.Mono.sleep_until clock time)
      (fun () -> Promise.await (fst unless))
  ;;

  let rec wait_for_players ~clock t =
    match t.state with
    | State { phase = Lobby players; _ } ->
      let give_up_at = after t.empty_since empty_lobby_span
      and now = t.now () in
      let is_late = not (Mtime.is_later give_up_at ~than:now) in
      if players = [] && is_late
      then expire t
      else (
        sleep_until
          ~clock
          (if is_late then after now empty_lobby_span else give_up_at)
          ~unless:t.left_lobby;
        wait_for_players ~clock t)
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
    let moves id = Option.bind (Hashtbl.find_opt t.seats id) Seat.take_move in
    let rec loop next_tick =
      (* The last tick comes early if the time is up before. *)
      let tick_at =
        on_grain (if Mtime.is_earlier time_up ~than:next_tick then time_up else next_tick)
      in
      (* Not looking out for the end is much cheaper, which matters at each tick. *)
      if Mtime.is_later tick_at ~than:(after (t.now ()) short_wait)
      then sleep_until ~clock tick_at ~unless:t.over
      else Eio.Time.Mono.sleep_until clock tick_at;
      match t.state with
      | State ({ phase = Running _; _ } as running) ->
        on_tick ~late:(seconds_since tick_at);
        apply t (Lifecycle.tick running ~moves ~elapsed:(seconds_since start));
        (* After falling behind, don't catch up. A match that is always late must also
           sleep, or the others on its domain would never run. *)
        let next_tick = after next_tick period
        and now = t.now () in
        loop (if Mtime.is_earlier next_tick ~than:now then after now period else next_tick)
      | State { phase = Lobby _; _ } | Over -> ()
    in
    loop (after start period)
  ;;

  let run ~clock ~on_tick t =
    Fun.protect
      ~finally:(fun () -> finish t (fun _ -> Aborted))
      (fun () ->
        wait_for_players ~clock t;
        play ~clock ~on_tick t)
  ;;

  let leave t (seat : Seat.t) =
    Hashtbl.remove t.seats seat.id;
    match t.state with
    | State lifecycle -> apply t (Lifecycle.leave lifecycle seat.id)
    | Over -> ()
  ;;

  let with_seat t f =
    match t.state with
    | Over -> Error Finished
    | State { phase = Running _; _ } -> Error Already_started
    | State ({ phase = Lobby _; _ } as lobby) ->
      let seat = Seat.create t.next_seat in
      t.next_seat <- t.next_seat + 1;
      Fun.protect
        ~finally:(fun () -> leave t seat)
        (fun () ->
          Hashtbl.replace t.seats seat.id seat;
          Seat.show seat (View (Game.waiting_view t.canvas t.rules));
          apply t (Lifecycle.join ~rng:t.rng lobby seat.id);
          Ok (f seat))
  ;;
end :
sig
  module Seat : sig
    type t

    (** What the match shows a player. *)
    type screen =
      | View of View.t
      | Game_over of Game.result  (** Final. *)
      | Aborted  (** Final: the match ended before the game did. *)

    (** Counts the players of a match. *)
    val id : t -> int

    (** Only the last move made during a tick counts. *)
    val move : t -> Game.move -> unit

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
    | Finished

  val refusal_to_string : refusal -> string

  (** A match waiting for players. It must then be {!run}. *)
  val create
    :  clock:_ Eio.Time.Mono.t
    -> canvas:Game.canvas
    -> notify:(status -> unit)
    -> Rules.t
    -> t

  (** Runs the match until it is over; a lobby that stays empty for a minute is
      abandoned. Whatever happens, every player is then told. [on_tick] is told by how
      many seconds each tick was late. *)
  val run : clock:_ Eio.Time.Mono.t -> on_tick:(late:float -> unit) -> t -> unit

  (** Ends the match, if it is a lobby with nobody in it. Otherwise notifies of its status
      again. *)
  val expire : t -> unit

  (** [with_seat t f] joins the match and calls [f] with the seat obtained. The seat is
      given up when [f] returns, raises or is cancelled. *)
  val with_seat : t -> (Seat.t -> 'a) -> ('a, refusal) result
end)
