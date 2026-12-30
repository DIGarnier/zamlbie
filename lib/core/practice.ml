(** Games that someone plays alone, to learn how to get out. It answers like a server, but
    it is for whoever has a clock to make time go by. *)

include (struct
  type t =
    { rules : Rules.t;
      new_game : unit -> Game.t;
      (* Where those who aren't the player go. *)
      others : Game.t -> int -> Game.move option;
      (* What changes besides the rules. *)
      help : Game.t -> Game.t;
      canvas : Game.canvas;
      mutable game : Game.t;
      mutable shown : Protocol.playing Protocol.event;
      mutable place : Level.pos option;
      mutable ticks : int;
      mutable round : int;
      mutable points : int;
      (* What the player asked for since the last tick. *)
      mutable move : Game.move option;
      mutable acts : bool;
      mutable panel : Panel.t option
    }

  let player = Lesson.player

  let nobody : Waiting.t =
    { here = 0; seats = 0; ready = 0; is_ready = false; starts_in = None }
  ;;

  (* The game must be new, or go on from the one that was shown. *)
  let show t =
    match Game.view ?last_seen_from:t.place t.game t.canvas player with
    | Some view when not (Game.is_over t.game) ->
      t.place
      <- List.find_map
           (fun ({ id; pos; _ } : Game.player) -> if id = player then Some pos else None)
           t.game.players;
      t.shown <- Update view
    | Some _ | None ->
      let result = Game.result t.game player in
      t.points <- t.points + Game.points result;
      t.shown
      <- Game_over
           { result;
             round = t.round;
             points = t.points;
             best = t.points;
             next = nobody
           }
  ;;

  let play ~others ?(help = Fun.id) rules new_game =
    let game = new_game ()
    and canvas = Game.canvas () in
    let t =
      { rules; new_game; others; help; canvas; game; shown = Waiting nobody; place = None; ticks = 0; round = 1;
        points = 0; move = None; acts = false; panel = None }
    in
    show t;
    t
  ;;

  let start ~rng rules =
    play ~others:(fun _ _ -> None) rules (fun () -> Game.start ~rng rules [ player ])
  ;;

  let start_lesson repair =
    play ~others:Lesson.zombie_moves ~help:Lesson.help (Lesson.rules repair) (Lesson.game repair)
  let lesson t = Lesson.step t.game

  let now t = t.shown

  let forget_keys t =
    t.move <- None;
    t.acts <- false;
    t.panel <- None
  ;;

  let tick t =
    match t.shown with
    | Waiting _ | Game_over _ -> ()
    | Update _ ->
      let ({ move; acts; panel; _ } : t) = t in
      forget_keys t;
      t.ticks <- t.ticks + 1;
      let elapsed = float t.ticks *. (Rules.config t.rules).tick_delta in
      let is_player id = id = player in
      t.game
      <- t.help
         @@ Game.step
           t.game
           ~moves:(fun id -> if is_player id then move else t.others t.game id)
           ~acts:(fun id -> is_player id && acts)
           ~panels:(fun id -> if is_player id then panel else None)
           ~elapsed;
      show t
  ;;

  let obey t (command : Protocol.command) =
    match (command, t.shown) with
    | Move move, Update _ -> t.move <- Some move
    | Act, Update _ -> t.acts <- true
    | Panel panel, Update _ -> t.panel <- Some panel
    | Ready, Game_over _ ->
      t.game <- t.new_game ();
      t.place <- None;
      t.ticks <- 0;
      t.round <- t.round + 1;
      forget_keys t;
      show t
    | (Move _ | Act | Panel _), Game_over _ | Ready, Update _ | Quit, _ | _, Waiting _ -> ()
  ;;
end :
sig
  type t

  val start : rng:Random.State.t -> Rules.t -> t

  (** With the game of a {!Lesson}. *)
  val start_lesson : Game_t.repair -> t

  (** What comes next, in that one. *)
  val lesson : t -> Lesson.step

  (** What a server would have sent last. *)
  val now : t -> Protocol.playing Protocol.event

  (** To call after each [tick_delta]. It does nothing between two games. *)
  val tick : t -> unit

  (** What the player asks for. The next game starts at once. *)
  val obey : t -> Protocol.command -> unit
end)
