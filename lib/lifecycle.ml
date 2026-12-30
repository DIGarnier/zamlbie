(** The states a match goes through, and every transition between them:

    {v
              /--(enough are ready)---> running --(everyone left)--> Abandon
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
        resting : int list
            (** They are there, but didn't ask for the game to start. Before the first one
                they wait for more players, and then for as long as they look at how the
                last one ended. *)
      }
      -> lobby phase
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
      were_first : int list;
      last_first : int list
    }

  type _ next =
    | Stay : 'state t -> 'state next
    | Start : running t -> lobby next
    | End : Game.t * lobby t -> running next
    | Abandon : _ next

  let create rules =
    { rules;
      phase = Lobby { ready = []; resting = [] };
      round = 0;
      were_first = [];
      last_first = []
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
    let turn id =
      if not (List.mem id t.were_first) then 0 else if List.mem id t.last_first then 2 else 1
    in
    let by_turn = List.map (fun id -> (turn id, Random.State.bits rng, id)) players in
    let by_turn = List.map (fun (_, _, id) -> id) (List.sort compare by_turn) in
    let game = Game.start ~first_zombies:by_turn ~rng t.rules players in
    let first = game.first_zombies in
    let had_theirs = List.exists (fun id -> turn id > 0) first in
    (* Once there aren't enough left, everyone waits for another turn. *)
    let before = if had_theirs then t.last_first else t.were_first in
    { t with
      phase = Running { game; here = players };
      round = t.round + 1;
      were_first = first @ List.filter (fun id -> not (List.mem id first)) before;
      last_first = first
    }
  ;;

  (* All who are there want to play the first game, or else they would not have come. *)
  let can_start ({ phase = Lobby { ready; resting }; _ } as t : lobby t) =
    match ready with
    | [] -> false
    | [ _ ] -> t.round = 0 && resting <> []
    | _ :: _ :: _ -> true
  ;;

  let stop_waiting ~rng ({ phase = Lobby { ready; _ }; _ } as t : lobby t) =
    if can_start t
    then Start (start ~rng t (if t.round = 0 then players t else ready))
    else Stay t
  ;;

  let start_if_ready ~rng ({ phase = Lobby { resting; ready }; _ } as t : lobby t) =
    match (resting, ready) with
    | [], _ :: _ when can_start t -> stop_waiting ~rng t
    | _ when t.round = 0 && is_full t -> Start (start ~rng t (players t))
    (* Whoever comes next must have the time to look around. *)
    | [], [ _ ] when t.round = 0 ->
      Stay { t with phase = Lobby { ready = []; resting = ready } }
    | _ -> Stay t
  ;;

  let join ~rng ({ phase = Lobby { ready; resting }; _ } as t : lobby t) id =
    if List.mem id (players t) || is_full t
    then Stay t
    else
      start_if_ready
        ~rng
        { t with
          phase =
            (if t.round = 0
             then Lobby { ready; resting = resting @ [ id ] }
             else Lobby { ready = ready @ [ id ]; resting })
        }
  ;;

  let get_ready ~rng ({ phase = Lobby { ready; resting }; _ } as t : lobby t) id =
    if List.mem id resting
    then (
      let resting = List.filter (( <> ) id) resting
      and ready = ready @ [ id ] in
      start_if_ready ~rng { t with phase = Lobby { ready; resting } })
    else Stay t
  ;;

  (* Whoever joined first has the most reasons to be ready. *)
  let rest t game here =
    let players = List.sort Int.compare here in
    End (game, { t with phase = Lobby { ready = []; resting = players } })
  ;;

  let leave (type state) ~rng (t : state t) id : state next =
    let without = List.filter (( <> ) id) in
    match t.phase with
    | Lobby lobby ->
      let ready = without lobby.ready
      and resting = without lobby.resting in
      if t.round > 0 && ready = [] && resting = []
      then Abandon
      else start_if_ready ~rng { t with phase = Lobby { ready; resting } }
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

  let tick ({ phase = Running { game; here }; _ } as t : running t) ~moves ~acts ~panels ~elapsed =
    let game = Game.step game ~moves ~acts ~panels ~elapsed in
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
      were_first : int list;
          (** Who has already been a zombie from the start. When too few haven't, it starts
              over with those of the last game. *)
      last_first : int list  (** Who was one in the last game. *)
    }

  (** What can come after a state. *)
  type _ next =
    | Stay : 'state t -> 'state next
    | Start : running t -> lobby next
    | End : Game.t * lobby t -> running next  (** A game, that is over. *)
    | Abandon : _ next

  val create : Rules.t -> lobby t

  (** In a lobby, those who are ready come last. *)
  val players : _ t -> int list

  (** No seat is left. *)
  val is_full : lobby t -> bool

  (** If it only waits for the others to be ready too. It takes someone who is, and another
      player; after the first game, two who are. *)
  val can_start : lobby t -> bool

  (** Seats a player if there is room. The first game starts if that was the last seat. *)
  val join : rng:Random.State.t -> lobby t -> int -> lobby next

  (** Someone who was resting is ready. The game starts if everyone is. *)
  val get_ready : rng:Random.State.t -> lobby t -> int -> lobby next

  (** Starts if it {!can_start}. The first game takes everyone, and the next ones leave out
      those who are still resting. *)
  val stop_waiting : rng:Random.State.t -> lobby t -> lobby next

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
    -> panels:(int -> Panel.t option)
    -> elapsed:float
    -> running next
end)
