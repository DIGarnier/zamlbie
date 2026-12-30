(** The panel that a player opened, on their side of the wire.

    [Act] opens the one in front of them. Then moves are those of a cursor, and [Act] presses
    what is there. They get out by holding the key, with [Quit], or by solving it. What they
    press changes at once, and the server is told how the whole panel is each time: it doesn't
    matter if it misses one. *)

type look =
  { panel : Panel.t;
    cursor : int option  (** None once there is nothing more to do. *)
  }

include (struct
  type opened =
    { cursor : int;
      since : float
    }

  type board =
    { panel : Panel.t;
      (* How it was when they came. *)
      first : Panel.t;
      (* When it was last changed here. *)
      touched : float;
      opened : opened option;
      (* How it was before each of the last presses, and when that was. *)
      before : (float * Panel.t) list
    }

  type t = board option

  let none = None

  (* By then, the server has heard of all that was done here. *)
  let patience = 1.5

  (* How long it stays when it is solved. *)
  let lasts = 0.9

  let middle = Puzzle.cells / 2

  let next t panel ~now =
    match (t, panel) with
    | Some board, Some panel when Panel.is_same board.panel panel ->
      if now < board.touched +. patience then t else Some { board with panel }
    | _, Some panel ->
      Some { panel; first = panel; touched = neg_infinity; opened = None; before = [] }
    | Some board, None when Panel.is_solved board.panel && now < board.touched +. lasts -> t
    | _, None -> None
  ;;

  let is_left_half_done t (now : Repair.task) =
    match (t, now) with
    | Some { panel; _ }, Panel now when Panel.is_same panel now -> false
    | Some { panel; first; _ }, _ ->
      not (Panel.is_solved panel || Panel.to_int panel = Panel.to_int first)
    | None, _ -> false
  ;;

  let is_open = function
    | Some { panel; opened = Some _; _ } -> not (Panel.is_solved panel)
    | Some _ | None -> false
  ;;

  let look t ~now : look option =
    match t with
    | Some { panel; opened = Some { cursor; _ }; touched; _ } ->
      if not (Panel.is_solved panel)
      then Some { panel; cursor = Some cursor }
      else if now < touched +. lasts
      then Some { panel; cursor = None }
      else None
    | Some { opened = None; _ } | None -> None
  ;;

  let press t i ~now : (t * Protocol.command) option =
    match t with
    | Some ({ panel; opened = Some opened; _ } as board)
      when is_open t && i >= 0 && i < Puzzle.cells ->
      let before = (now, panel) :: List.filteri (fun i _ -> i < 1) board.before in
      let panel = Panel.press panel i in
      let opened = Some { opened with cursor = i } in
      Some (Some { board with panel; touched = now; opened; before }, Panel panel)
    | Some _ | None -> None
  ;;

  let steer cursor (move : Game.move) =
    let x = cursor mod Puzzle.size
    and y = cursor / Puzzle.size in
    let within i = Int.max 0 (Int.min (Puzzle.size - 1) i) in
    let x, y =
      match move with
      | `Up -> (x, within (y - 1))
      | `Down -> (x, within (y + 1))
      | `Left -> (within (x - 1), y)
      | `Right -> (within (x + 1), y)
    in
    (y * Puzzle.size) + x
  ;;

  let obey ?(opens = true) t (command : Protocol.command) ~now : t * Protocol.command option =
    match (t, command) with
    | Some ({ opened = Some opened; _ } as board), Move move when is_open t ->
      let opened = Some { opened with cursor = steer opened.cursor move } in
      (Some { board with opened }, None)
    | Some { opened = Some { cursor; _ }; _ }, Act when is_open t ->
      (match press t cursor ~now with
       | Some (t, command) -> (t, Some command)
       | None -> (t, None))
    | Some board, Quit when Option.is_some (look t ~now) ->
      (Some { board with opened = None }, None)
    | Some { panel; _ }, Act when not (opens || Panel.is_solved panel) -> (t, Some Act)
    | Some board, Act when not (Panel.is_solved board.panel) ->
      (Some { board with opened = Some { cursor = middle; since = now }; before = [] }, None)
    (* It is only there for them to see that it is solved. *)
    | Some _, Act -> (t, None)
    | (Some _ | None), _ -> (t, Some command)
  ;;

  let hold t ~since ~now : t * Protocol.command option =
    match t with
    | Some ({ opened = Some opened; _ } as board) when is_open t ->
      (* Not when it is the key that opened it. *)
      let opened = if opened.since >= since then Some opened else None in
      (* The first one is the last of the list. *)
      let undone = List.filter (fun (time, _) -> time >= since) board.before in
      (match List.rev undone with
       | (_, panel) :: _ ->
         (Some { board with panel; touched = now; opened; before = [] }, Some (Panel panel))
       | [] -> (Some { board with opened }, None))
    | Some _ | None -> (t, None)
  ;;
end :
sig
  type t

  (** There is no panel. *)
  val none : t

  (** When a view comes, with the panel that is in it. *)
  val next : t -> Panel.t option -> now:float -> t

  (** What the player does, and what is left of it for the server. [opens] is whether [Act]
      is for the panel, when it is not open yet. *)
  val obey : ?opens:bool -> t -> Protocol.command -> now:float -> t * Protocol.command option

  (** They touch a cell, of a panel that is open. *)
  val press : t -> int -> now:float -> (t * Protocol.command) option

  (** They have held the key down [since] then. They get out, and what it pressed on its way
      down is undone. *)
  val hold : t -> since:float -> now:float -> t * Protocol.command option

  val is_open : t -> bool

  (** Whether they changed it without solving it, and now do something else. *)
  val is_left_half_done : t -> Repair.task -> bool

  (** What to show. It stays for a moment once it is solved. *)
  val look : t -> now:float -> look option
end)
