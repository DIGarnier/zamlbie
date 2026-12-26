(** Games that someone plays alone, to learn how to get out. It answers like a server, but
    it is for whoever has a clock to make time go by. *)

include (struct
  type t =
    { rng : Random.State.t;
      rules : Rules.t;
      canvas : Game.canvas;
      mutable game : Game.t;
      mutable shown : Protocol.playing Protocol.event;
      mutable place : Level.pos option;
      mutable ticks : int;
      mutable round : int;
      mutable points : int;
      (* What the player asked for since the last tick. *)
      mutable move : Game.move option;
      mutable acts : bool
    }

  let player = 0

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
             here = 0;
             ready = 0;
             is_ready = false;
             starts_in = None
           }
  ;;

  let start ~rng rules =
    let game = Game.start ~rng rules [ player ]
    and canvas = Game.canvas () in
    let shown : _ Protocol.event = Update (Game.waiting_view canvas rules) in
    let t =
      { rng; rules; canvas; game; shown; place = None; ticks = 0; round = 1; points = 0;
        move = None; acts = false }
    in
    show t;
    t
  ;;

  let now t = t.shown

  let tick t =
    match t.shown with
    | Game_over _ -> ()
    | Update _ ->
      let move = t.move
      and acts = t.acts in
      t.move <- None;
      t.acts <- false;
      t.ticks <- t.ticks + 1;
      let elapsed = float t.ticks *. (Rules.config t.rules).tick_delta in
      t.game <- Game.step t.game ~moves:(fun _ -> move) ~acts:(fun _ -> acts) ~elapsed;
      show t
  ;;

  let obey t (command : Protocol.command) =
    match (command, t.shown) with
    | Move move, Update _ -> t.move <- Some move
    | Act, Update _ -> t.acts <- true
    | Play_again, Game_over _ ->
      t.game <- Game.start ~rng:t.rng t.rules [ player ];
      t.place <- None;
      t.ticks <- 0;
      t.round <- t.round + 1;
      t.move <- None;
      t.acts <- false;
      show t
    | (Move _ | Act), Game_over _ | Play_again, Update _ | Quit, _ -> ()
  ;;
end :
sig
  type t

  val start : rng:Random.State.t -> Rules.t -> t

  (** What a server would have sent last. *)
  val now : t -> Protocol.playing Protocol.event

  (** To call after each [tick_delta]. It does nothing between two games. *)
  val tick : t -> unit

  (** What the player asks for. The next game starts at once. *)
  val obey : t -> Protocol.command -> unit
end)
