(** The states a match goes through, and every transition between them:

    {v
      lobby --(last seat taken)--> running --(it is over)--> End
        |                             \---(everyone left)--> Abandon
        \--(nobody came)-----------------------------------> Abandon
    v}

    A lifecycle is typed by its state, and {!next} is the arrows of the drawing. So a
    lobby can't be ticked, nobody can join a running game, and a game that went back to
    being a lobby is not a case to handle: it can't be written. Once a match is over there
    is no lifecycle left, only how it ended. *)

type lobby = private Lobby_state
type running = private Running_state

type _ phase =
  | Lobby : int list -> lobby phase
  (** The players waiting; always fewer than there are seats. *)
  | Running : Game.t -> running phase  (** Always has a player inside. *)

include (struct
  type 'state t =
    { rules : Rules.t;
      phase : 'state phase
    }

  type _ next =
    | Stay : 'state t -> 'state next
    | Start : running t -> lobby next
    | End : Game.t -> running next
    | Abandon : _ next

  let create rules = { rules; phase = Lobby [] }

  let join ~rng ({ rules; phase = Lobby players } as t) id =
    if List.mem id players
    then Stay t
    else (
      let players = players @ [ id ] in
      if List.length players < (Rules.config rules).max_player_count
      then Stay { rules; phase = Lobby players }
      else Start { rules; phase = Running (Game.start ~rng rules players) })
  ;;

  let leave (type state) (t : state t) id : state next =
    match t.phase with
    | Lobby players -> Stay { t with phase = Lobby (List.filter (( <> ) id) players) }
    | Running game ->
      let game = Game.remove_player game id in
      if game.players <> []
      then Stay { t with phase = Running game }
      else if game.escaped <> []
      then End game
      else Abandon
  ;;

  let expire ({ phase = Lobby players; _ } as t) = if players = [] then Abandon else Stay t

  let tick ({ rules; phase = Running game } : running t) ~moves ~elapsed =
    let game = Game.step game ~moves ~elapsed in
    if Game.is_over game then End game else Stay { rules; phase = Running game }
  ;;
end :
sig
  type 'state t = private
    { rules : Rules.t;
      phase : 'state phase
    }

  (** What can come after a state. *)
  type _ next =
    | Stay : 'state t -> 'state next
    | Start : running t -> lobby next
    | End : Game.t -> running next
    | Abandon : _ next

  val create : Rules.t -> lobby t

  (** Seats a player, and starts the game if they take the last seat. *)
  val join : rng:Random.State.t -> lobby t -> int -> lobby next

  (** Does nothing for a player who isn't there. *)
  val leave : 'state t -> int -> 'state next

  (** Gives up on the lobby if nobody is in it. *)
  val expire : lobby t -> lobby next

  (** Plays one tick, [elapsed] seconds after the start. *)
  val tick
    :  running t
    -> moves:(int -> Game.move option)
    -> elapsed:float
    -> running next
end)
