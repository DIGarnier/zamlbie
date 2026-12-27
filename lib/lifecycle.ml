(** The states a match goes through, and every transition between them:

    {v
              /--(everyone is ready)--> running --(everyone left)--> Abandon
      --> lobby <-----(it is over)-------/
              \--(nobody came, or stayed)--------------------------> Abandon
    v}

    A lifecycle is typed by its state, and {!next} is the arrows of the drawing. So a
    lobby can't be ticked, and nobody can join a running game: these are not cases to
    handle, they can't be written. *)

type lobby = private Lobby_state
type running = private Running_state

type _ phase =
  | Lobby :
      { ready : int list;
        resting : int list;
            (** They have played, and have not said yet that they want to play again. *)
        needed : int  (** How many must be ready to play. *)
      }
      -> lobby phase  (** Someone is resting, or fewer are ready than needed. *)
  | Running :
      { game : Game.t;
        here : int list  (** Never empty. They play, or escaped. *)
      }
      -> running phase

include (struct
  type 'state t =
    { rules : Rules.t;
      phase : 'state phase;
      round : int;
      were_first : int list
    }

  type _ next =
    | Stay : 'state t -> 'state next
    | Start : running t -> lobby next
    | End : Game.t * lobby t -> running next
    | Abandon : _ next

  let create rules =
    let needed = (Rules.config rules).max_player_count in
    { rules;
      phase = Lobby { ready = []; resting = []; needed };
      round = 0;
      were_first = []
    }
  ;;

  let players (type state) (t : state t) =
    match t.phase with
    | Lobby { ready; resting; _ } -> resting @ ready
    | Running { here; _ } -> here
  ;;

  let is_full (t : lobby t) =
    List.length (players t) >= (Rules.config t.rules).max_player_count
  ;;

  let start ~rng t players =
    (* Everybody gets their turn. *)
    let waiting_for_turn been = List.filter (fun id -> not (List.mem id been)) players in
    let were_first, first_zombies =
      match (waiting_for_turn t.were_first, t.were_first) with
      | [], last :: _ -> ([ last ], waiting_for_turn [ last ])
      | turn, been -> (been, turn)
    in
    let game = Game.start ~first_zombies ~rng t.rules players in
    { t with
      phase = Running { game; here = players };
      round = t.round + 1;
      were_first = game.first_zombies @ were_first
    }
  ;;

  let can_start ({ phase = Lobby { ready; needed; _ }; _ } : lobby t) =
    List.length ready >= needed
  ;;

  let start_without_resting ~rng ({ phase = Lobby { ready; _ }; _ } as t : lobby t) =
    if can_start t then Start (start ~rng t ready) else Stay t
  ;;

  let start_if_ready ~rng ({ phase = Lobby { resting; _ }; _ } as t : lobby t) =
    if resting = [] then start_without_resting ~rng t else Stay t
  ;;

  let join ~rng ({ phase = Lobby lobby; _ } as t : lobby t) id =
    if List.mem id (players t) || is_full t
    then Stay t
    else (
      let ready = lobby.ready @ [ id ] in
      start_if_ready ~rng { t with phase = Lobby { lobby with ready } })
  ;;

  let play_again ~rng ({ phase = Lobby lobby; _ } as t : lobby t) id =
    if List.mem id lobby.resting
    then (
      let resting = List.filter (( <> ) id) lobby.resting
      and ready = lobby.ready @ [ id ] in
      start_if_ready ~rng { t with phase = Lobby { lobby with ready; resting } })
    else Stay t
  ;;

  (* Whoever joined first has the most reasons to be ready. *)
  let rest t game here =
    let players = List.sort Int.compare here in
    End (game, { t with phase = Lobby { ready = []; resting = players; needed = 2 } })
  ;;

  let leave (type state) ~rng (t : state t) id : state next =
    let without = List.filter (( <> ) id) in
    match t.phase with
    | Lobby lobby ->
      let ready = without lobby.ready
      and resting = without lobby.resting in
      if t.round > 0 && ready = [] && resting = []
      then Abandon
      else start_if_ready ~rng { t with phase = Lobby { lobby with ready; resting } }
    | Running { game; here } ->
      let game = Game.remove_player game id
      and here = without here in
      if here = []
      then Abandon
      else if game.players = []
      then rest t game here
      else Stay { t with phase = Running { game; here } }
  ;;

  let expire (t : lobby t) = if t.round > 0 || players t = [] then Abandon else Stay t

  let tick ({ phase = Running { game; here }; _ } as t : running t) ~moves ~acts ~wires ~elapsed =
    let game = Game.step game ~moves ~acts ~wires ~elapsed in
    if Game.is_over game
    then rest t game here
    else Stay { t with phase = Running { game; here } }
  ;;
end :
sig
  type 'state t = private
    { rules : Rules.t;
      phase : 'state phase;
      round : int;  (** How many games were started. *)
      were_first : int list
          (** Who has already been the first zombie, the last one first. When everybody has,
              it starts over. *)
    }

  (** What can come after a state. *)
  type _ next =
    | Stay : 'state t -> 'state next
    | Start : running t -> lobby next
    | End : Game.t * lobby t -> running next  (** A game, that is over. *)
    | Abandon : _ next

  (** Its first game needs as many players as there are seats, the next ones only two. *)
  val create : Rules.t -> lobby t

  (** In a lobby, those who are ready come last. *)
  val players : _ t -> int list

  (** No seat is left. *)
  val is_full : lobby t -> bool

  (** If those who are ready are enough. *)
  val can_start : lobby t -> bool

  (** Seats a player if there is room, and starts the game if everyone is now ready. *)
  val join : rng:Random.State.t -> lobby t -> int -> lobby next

  (** Someone who was resting is ready. *)
  val play_again : rng:Random.State.t -> lobby t -> int -> lobby next

  (** Leaves those who are still resting out, if there are enough others. *)
  val start_without_resting : rng:Random.State.t -> lobby t -> lobby next

  (** Does nothing for a player who isn't there. The others may have been waiting for
      them. *)
  val leave : rng:Random.State.t -> 'state t -> int -> 'state next

  (** Gives up on a lobby if nobody has ever come, or if they have already played. *)
  val expire : lobby t -> lobby next

  (** Plays one tick, [elapsed] seconds after the start. *)
  val tick
    :  running t
    -> moves:(int -> Game.move option)
    -> acts:(int -> bool)
    -> wires:(int -> Wiring.turns option)
    -> elapsed:float
    -> running next
end)
