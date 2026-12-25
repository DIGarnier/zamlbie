(** The states a match goes through, and every transition between them:

    {v
      Lobby --(last seat taken)--> Running --(a side wins)-------> Over (Won _)
        |                             \-----(everyone has left)--> Over Abandoned
        \--(nobody came)-----------------------------------------> Over Abandoned
    v}

    Transitions are pure and total. Whatever arrives in whatever state, such as a
    player leaving twice or joining too late, has a defined result. *)

type outcome =
  | Won of Game.role
  | Abandoned

type phase =
  | Lobby of int list  (** The players waiting; always fewer than there are seats. *)
  | Running of Game.t  (** Always has at least one player. *)
  | Over of outcome

type refusal =
  | Already_started
  | Finished

include (struct
  type t =
    { rules : Rules.t;
      phase : phase
    }

  let create rules = { rules; phase = Lobby [] }

  let join ~rng t id =
    match t.phase with
    | Running _ -> Error Already_started
    | Over _ -> Error Finished
    | Lobby players when List.mem id players -> Ok t
    | Lobby players ->
      let players = players @ [ id ] in
      let seats = (Rules.config t.rules).max_player_count in
      if List.length players < seats
      then Ok { t with phase = Lobby players }
      else Ok { t with phase = Running (Game.start ~rng t.rules players) }
  ;;

  let leave t id =
    match t.phase with
    | Lobby players -> { t with phase = Lobby (List.filter (( <> ) id) players) }
    | Running game ->
      let game = Game.remove_player game id in
      let phase = if game.players = [] then Over Abandoned else Running game in
      { t with phase }
    | Over _ -> t
  ;;

  let expire t =
    match t.phase with
    | Lobby [] -> { t with phase = Over Abandoned }
    | Lobby (_ :: _) | Running _ | Over _ -> t
  ;;

  let tick t ~moves ~elapsed =
    match t.phase with
    | Lobby _ | Over _ -> t
    | Running game ->
      let game = Game.step game ~moves in
      let phase =
        match Game.winner game ~elapsed with
        | None -> Running game
        | Some role -> Over (Won role)
      in
      { t with phase }
  ;;
end :
sig
  type t = private
    { rules : Rules.t;
      phase : phase
    }

  val create : Rules.t -> t

  (** Seats a player, and starts the game if they take the last seat. *)
  val join : rng:Random.State.t -> t -> int -> (t, refusal) result

  val leave : t -> int -> t

  (** Gives up on a lobby nobody is in; changes nothing in any other state. *)
  val expire : t -> t

  (** Plays one tick of a running game, [elapsed] seconds after it started. *)
  val tick : t -> moves:(int -> Game_t.move option) -> elapsed:float -> t
end)
