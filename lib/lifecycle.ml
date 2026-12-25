type outcome =
  | Won of Game.role
  | Abandoned

type phase =
  | Lobby of int list
  | Running of Game.t
  | Over of outcome

type refusal =
  | Already_started
  | Finished

type t =
  { rules : Rules.t;
    phase : phase
  }

let create rules = { rules; phase = Lobby [] }
let phase t = t.phase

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
    let phase = if Game.players game = [] then Over Abandoned else Running game in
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
