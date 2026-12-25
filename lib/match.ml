(** A match as an actor: one fiber runs its {!Lifecycle} and owns all of its
    state. The rest of the server, on any domain, only holds a [t], through which
    it sends events, and the {!Seat} of a player. *)

open Eio.Std

include (struct
  module Seat = struct
    type screen =
      | View of View.t
      | Game_over of Game.role
      | Aborted

    type t =
      { id : int;
        moves : Game.move Latest.t;
        screens : screen Latest.t
      }

    let ids = Atomic.make 0

    let create () =
      { id = Atomic.fetch_and_add ids 1; moves = Latest.create (); screens = Latest.create () }
    ;;

    let id t = t.id
    let move t move = Latest.put t.moves move
    let next_screen t = Latest.await t.screens
  end

  type event =
    | Join of Seat.t * (unit, Lifecycle.refusal) result Promise.u
    | Leave of int
    | Make_room  (** Too many matches: give up on this one if nobody is in it. *)

  (* What the lobby list shows of a match, published by its actor. *)
  type status =
    | Open of { players : int }
    | Closed

  type t =
    { id : int;
      home : Domains.home;
      rules : Rules.t;
      inbox : event Eio.Stream.t;
      status : status Atomic.t;
      (* Resolved when the actor stops reading [inbox]. *)
      ended : unit Promise.t;
      end_ : unit Promise.u
    }

  type refusal =
    | Not_found
    | Refused of Lifecycle.refusal

  let refusal_to_string = function
    | Not_found -> "Game not found!"
    | Refused Already_started -> "Game already started!"
    | Refused Finished -> "Game already finished!"
  ;;

  let id t = t.id
  let home t = t.home

  module Registry = struct
    let mutex = Mutex.create ()
    let matches : (int, t) Hashtbl.t = Hashtbl.create 64
    let next_id = Atomic.make 0
    let with_matches f = Mutex.protect mutex (fun () -> f matches)
    let find id = with_matches (fun matches -> Hashtbl.find_opt matches id)
    let add t = with_matches (fun matches -> Hashtbl.replace matches t.id t)
    let remove t = with_matches (fun matches -> Hashtbl.remove matches t.id)
    let count () = with_matches Hashtbl.length

    (* The match can't be found from then on, so only one caller gets it. *)
    let take_oldest_empty_lobby () =
      with_matches (fun matches ->
        let older t = function
          | Some oldest when oldest.id < t.id -> Some oldest
          | Some _ | None -> Some t
        in
        let oldest =
          Hashtbl.fold
            (fun _ t oldest ->
              match Atomic.get t.status with
              | Open { players = 0 } -> older t oldest
              | Open _ | Closed -> oldest)
            matches
            None
        in
        Option.iter (fun t -> Hashtbl.remove matches t.id) oldest;
        oldest)
    ;;

    let to_list () = with_matches (fun matches -> List.of_seq (Hashtbl.to_seq_values matches))
  end

  let find = Registry.find

  let max_matches = 2000

  (* Sends an event unless the match has ended, in which case nobody would read it. *)
  let post t event =
    Fiber.first (fun () -> Eio.Stream.add t.inbox event) (fun () -> Promise.await t.ended)
  ;;

  let there_is_room () =
    Registry.count () < max_matches
    ||
    match Registry.take_oldest_empty_lobby () with
    | None -> false
    | Some lobby ->
      post lobby Make_room;
      true
  ;;

  let create ~home rules =
    if not (there_is_room ())
    then None
    else (
      let ended, end_ = Promise.create () in
      let t =
        { id = Atomic.fetch_and_add Registry.next_id 1;
          home;
          rules;
          inbox = Eio.Stream.create 64;
          status = Atomic.make (Open { players = 0 });
          ended;
          end_
        }
      in
      Registry.add t;
      Some t)
  ;;

  let lobbies () =
    Registry.to_list ()
    |> List.filter_map (fun t ->
      match Atomic.get t.status with
      | Closed -> None
      | Open { players } ->
        let config = Rules.config t.rules in
        Some
          { Game_t.game_id = t.id;
            current_players = players;
            max_players = config.max_player_count;
            config_preview =
              Printf.sprintf
                "%dx%d, %d floors"
                config.width
                config.height
                config.number_of_floor
          })
    |> List.sort (fun (a : Game_t.lobby_info) (b : Game_t.lobby_info) ->
      Int.compare a.game_id b.game_id)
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

  (* Events can wait this long to be handled. *)
  let short_wait = Mtime.Span.(100 * ms)

  let run ~clock t =
    let rng = Random.State.make_self_init () in
    let canvas = lazy (Game.canvas ()) in
    let waiting_view = lazy (Game.waiting_view t.rules) in
    let seats : (int, Seat.t) Hashtbl.t = Hashtbl.create 8 in
    let show (seat : Seat.t) view = Latest.put seat.screens (View view) in
    let show_all screen =
      Hashtbl.iter (fun _ (seat : Seat.t) -> Latest.put seat.screens screen) seats
    in
    let publish_status lifecycle =
      Atomic.set
        t.status
        (match lifecycle.Lifecycle.phase with
         | Lobby players -> Open { players = List.length players }
         | Running _ | Over _ -> Closed)
    in
    let handle lifecycle = function
      | Leave id ->
        Hashtbl.remove seats id;
        let lifecycle = Lifecycle.leave lifecycle id in
        publish_status lifecycle;
        lifecycle
      | Make_room ->
        let lifecycle = Lifecycle.expire lifecycle in
        (match lifecycle.phase with
         | Over _ -> ()
         (* Someone came in just before. *)
         | Lobby _ | Running _ -> Registry.add t);
        lifecycle
      | Join (seat, reply) ->
        (match Lifecycle.join ~rng lifecycle seat.id with
         | Error _ as refused ->
           Promise.resolve reply (Result.map ignore refused);
           lifecycle
         | Ok lifecycle ->
           Hashtbl.replace seats seat.id seat;
           publish_status lifecycle;
           show seat (Lazy.force waiting_view);
           Promise.resolve reply (Ok ());
           lifecycle)
    in
    let show_game game =
      Hashtbl.iter
        (fun id seat -> Option.iter (show seat) (Game.view game (Lazy.force canvas) id))
        seats
    in
    let period =
      let seconds = (Rules.config t.rules).tick_delta in
      Mtime.Span.of_uint64_ns (Int64.of_float (seconds *. 1e9))
    in
    let time_limit = Mtime.Span.((Rules.config t.rules).time_limit * s) in
    let now () = Eio.Time.Mono.now clock in
    let after time span = Option.value (Mtime.add_span time span) ~default:time in
    let seconds_since start =
      Int64.to_float (Mtime.Span.to_uint64_ns (Mtime.span start (now ()))) /. 1e9
    in
    let moves id =
      Option.bind (Hashtbl.find_opt seats id) (fun (seat : Seat.t) -> Latest.take seat.moves)
    in
    let next_event_until time =
      Fiber.first
        (* Both may succeed at once, and an event must not be lost. *)
        ~combine:(fun a b -> if Option.is_some a then a else b)
        (fun () -> Some (Eio.Stream.take t.inbox))
        (fun () ->
          Eio.Time.Mono.sleep_until clock time;
          None)
    in
    (* Only those already there, so that new ones can't delay the tick. *)
    let rec handle_waiting count lifecycle =
      match if count > 0 then Eio.Stream.take_nonblocking t.inbox else None with
      | None -> lifecycle
      | Some event -> handle_waiting (count - 1) (handle lifecycle event)
    in
    let rec handle_events_until time lifecycle =
      let now = now () in
      if not (Mtime.is_later time ~than:(after now short_wait))
      then (
        (* Much cheaper than also waiting for events, which matters at each tick. *)
        if Mtime.is_later time ~than:now then Eio.Time.Mono.sleep_until clock time;
        handle_waiting (Eio.Stream.length t.inbox) lifecycle)
      else (
        match next_event_until time with
        | None -> lifecycle
        | Some event -> handle_events_until time (handle lifecycle event))
    in
    let empty_lobby_span = Mtime.Span.(1 * min) in
    let rec wait_for_players lifecycle =
      match lifecycle.Lifecycle.phase with
      | Lobby [] ->
        (match next_event_until (after (now ()) empty_lobby_span) with
         | Some event -> wait_for_players (handle lifecycle event)
         | None -> wait_for_players (Lifecycle.expire lifecycle))
      | Lobby _ -> wait_for_players (handle lifecycle (Eio.Stream.take t.inbox))
      | Running game ->
        (* Keys pressed while waiting don't count. *)
        Hashtbl.iter
          (fun _ (seat : Seat.t) -> ignore (Latest.take seat.moves : Game.move option))
          seats;
        show_game game;
        let start = now () in
        play lifecycle ~start ~next_tick:(after start period)
      | Over outcome -> outcome
    and play lifecycle ~start ~next_tick =
      (* The last tick comes early if the time is up before. *)
      let time_up = after start time_limit in
      let next_tick = if Mtime.is_earlier time_up ~than:next_tick then time_up else next_tick in
      let lifecycle = handle_events_until (on_grain next_tick) lifecycle in
      let lifecycle = Lifecycle.tick lifecycle ~moves ~elapsed:(seconds_since start) in
      match lifecycle.Lifecycle.phase with
      | Over outcome -> outcome
      | Lobby _ -> wait_for_players lifecycle
      | Running game ->
        show_game game;
        (* After falling behind, don't catch up. A match that is always late must also
           sleep, or the others on its domain would never run. *)
        let next_tick = after next_tick period
        and now = now () in
        play
          lifecycle
          ~start
          ~next_tick:(if Mtime.is_earlier next_tick ~than:now then after now period else next_tick)
    in
    Fun.protect
      ~finally:(fun () ->
        Registry.remove t;
        Atomic.set t.status Closed;
        Promise.resolve t.end_ ())
      (fun () ->
        match wait_for_players (Lifecycle.create t.rules) with
        | Won role -> show_all (Game_over role)
        | Abandoned -> show_all Aborted
        | exception exn ->
          let backtrace = Printexc.get_raw_backtrace () in
          show_all Aborted;
          Printexc.raise_with_backtrace exn backtrace)
  ;;

  let join t seat =
    let answer, reply = Promise.create () in
    Fiber.first
      (fun () ->
        Eio.Stream.add t.inbox (Join (seat, reply));
        Promise.await answer)
      (fun () ->
        Promise.await t.ended;
        (* The answer may have come just before. *)
        Option.value (Promise.peek answer) ~default:(Error Lifecycle.Finished))
  ;;

  let with_seat id f =
    match find id with
    | None -> Error Not_found
    | Some t ->
      let seat = Seat.create () in
      (* The seat is given up even if we are cancelled before knowing whether we
         got it: leaving a match one is not in does nothing. *)
      Fun.protect
        ~finally:(fun () -> Eio.Cancel.protect (fun () -> post t (Leave seat.id)))
        (fun () ->
          match join t seat with
          | Error refusal -> Error (Refused refusal)
          | Ok () -> Ok (f seat))
  ;;
end :
sig
  module Seat : sig
    type t

    (** What the match shows a player. *)
    type screen =
      | View of View.t
      | Game_over of Game.role  (** Final. *)
      | Aborted  (** Final: the match ended without a winner. *)

    val id : t -> int

    (** Only the last move made during a tick counts. *)
    val move : t -> Game.move -> unit

    (** Waits for something new to show. A player too slow to see every view
        misses the older ones, but never the final screen. *)
    val next_screen : t -> screen
  end

  type t

  type refusal =
    | Not_found
    | Refused of Lifecycle.refusal

  val refusal_to_string : refusal -> string

  (** Registers a new match, waiting for players. It must then be {!run}. If
      there are too many matches the oldest empty lobby is given up, and [None] is
      returned if there is no such lobby. *)
  val create : home:Domains.home -> Rules.t -> t option

  val id : t -> int

  (** The domain it should run on, and its players' connections with it. Joining from
      another domain works too, but costs more. *)
  val home : t -> Domains.home

  val find : int -> t option

  (** The matches players can still join. *)
  val lobbies : unit -> Game_t.lobby_list

  (** Runs the match until it is over; a lobby that stays empty for a minute is
      abandoned. Whatever happens, it is then unregistered and every player is
      told. *)
  val run : clock:_ Eio.Time.Mono.t -> t -> unit

  (** [with_seat id f] joins a match and calls [f] with the seat obtained. The
      seat is given up when [f] returns, raises or is cancelled. *)
  val with_seat : int -> (Seat.t -> 'a) -> ('a, refusal) result
end)
