(* What the player sees must be on the screen: nothing the server sends may be hidden
   by what is drawn in front of it. *)

open Zamlbie

let check what ok = if not ok then failwith what
let rng = Random.State.make [| 25 |]
let int bound = Random.State.int rng bound
let generator lamps = View.Generator { lamps }

let tiles =
  [ View.Floor; Wall; Glass; Stairs_up; Stairs_down; Human; Zombie; Exit_closed; Exit_open;
    Daylight;    generator 0; generator View.lamps; Shelf;
    Barricade { planks = 1 }; Barricade { planks = View.planks };
    Tracks { freshness = 1 }; Tracks { freshness = View.freshest }
  ]
;;

(* Large enough for any scene. *)
let width = 140
let height = 100

let view
  ?(floor = 0)
  ?(seed = 0)
  ?(place = 0)
  ?moved
  ?(danger = 0)
  ?(stage = View.Playing)
  ?(needed = 1)
  ?(seconds_left = 9)
  ?(catches = 0)
  ?(countdown = 0)
  ?(under = View.Floor)
  ?scent
  cells
  =
  let builder = View.Builder.create ~max_cells:(1 + (2 * List.length cells)) in
  View.Builder.start builder ~floor;
  View.Builder.set_status builder stage ~needed ~danger ~seconds_left ~catches ~countdown;
  View.Builder.add builder ~x:0 ~y:0 under;
  View.Builder.take_as_under builder;
  View.Builder.set_elsewhere builder ~seed ~place;
  Option.iter (fun (dx, dy) -> View.Builder.set_moved builder ~dx ~dy) moved;
  Option.iter (fun (way, dx, dy) -> View.Builder.set_scent builder way ~dx ~dy) scent;
  (* As the server does: what people stand on, then people. *)
  let is_someone (_, tile) = tile = View.Human || tile = Zombie in
  let people, grounds = List.partition is_someone cells in
  let under_people =
    List.filter_map
      (fun (cell, _) ->
        if cell = (0, 0) || List.mem_assoc cell grounds then None else Some (cell, View.Floor))
      people
  in
  List.iter
    (fun ((x, y), tile) -> View.Builder.add builder ~x ~y tile)
    (under_people @ grounds @ people);
  View.Builder.finish builder
;;

let scene ?floor cells = Scene.of_view (view ?floor cells)

(* The same, once some of the time of the game is over. *)
let scene_later ?needed ~time_gone cells =
  let before = Scene.of_view (view ~seconds_left:100 cells) in
  let seconds_left = 100 - time_gone in
  Scene.of_view ~before (view ?needed ~moved:(0, 0) ~seconds_left cells)
;;

let draw scene = Picture.draw scene ~width ~height

(* Enough for a few cells around the player. *)
let draw_small scene = Picture.draw scene ~width:70 ~height:50

(* How many pixels anyone would say are different. *)
let differences a b =
  let count = ref 0 in
  for y = 0 to Picture.height a - 1 do
    for x = 0 to Picture.width a - 1 do
      let a = Picture.pixel a ~x ~y
      and b = Picture.pixel b ~x ~y in
      if abs (a.r - b.r) + abs (a.g - b.g) + abs (a.b - b.b) >= 24 then incr count
    done
  done;
  !count
;;

(* Any mix of tiles, even those no level has. *)
let random_cells () =
  let some_tiles =
    Array.of_list (View.Floor :: Wall :: List.filter (fun _ -> int 3 > 0) tiles)
  in
  let reach = 1 + int 4 in
  let hidden = int 4 in
  let cells = ref [] in
  for y = -reach to reach do
    for x = -reach to reach do
      if (x, y) = (0, 0)
      then cells := ((x, y), if int 2 = 0 then View.Human else Zombie) :: !cells
      else if int 10 >= hidden
      then cells := ((x, y), some_tiles.(int (Array.length some_tiles))) :: !cells
    done
  done;
  !cells
;;

let test_nothing_is_hidden () =
  let least = Hashtbl.create 50 in
  for _ = 1 to 700 do
    let cells = random_cells () in
    let floor = int 50 in
    (* Even in the dark, among stains and red lights. *)
    let seed = int 65_536
    and time_gone = int 101
    and needed = int 2
    and time = float (int 100) /. 7.
    and place = (int 7 - 3, int 7 - 3) in
    let before =
      let alone ?moved () = view ~floor ~seed ~seconds_left:100 ?moved [ ((0, 0), View.Human) ] in
      Scene.of_view ~before:(Scene.of_view (alone ())) (alone ~moved:place ())
    in
    let draw_small cells =
      let seconds_left = 100 - time_gone in
      let scene =
        Scene.of_view ~before (view ~floor ~needed ~seconds_left ~moved:(0, 0) cells)
      in
      Picture.draw ~time scene ~width:70 ~height:50
    in
    let picture = draw_small cells in
    let position, tile = List.nth cells (int (List.length cells)) in
    List.iter
      (fun other ->
        if other <> tile
        then (
          let changed =
            List.map (fun (p, t) -> (p, if p = position then other else t)) cells
          in
          let n = differences picture (draw_small changed) in
          let pair = (min tile other, max tile other) in
          let before = Option.value (Hashtbl.find_opt least pair) ~default:max_int in
          Hashtbl.replace least pair (min before n)))
      tiles
  done;
  check "all pairs of tiles were compared" (Hashtbl.length least = 136);
  (* Someone in front of a cell, or a shelf, already hides half of its 24 pixels, and a few
     others look alike by chance. Tracks are only two feet on the floor, and the planks of a
     barricade a row each. *)
  Hashtbl.iter
    (fun pair n ->
      let enough =
        match pair with
        | View.Floor, View.Tracks _ | Tracks _, Tracks _ -> 2
        | Barricade _, Barricade _ -> 6
        | _ -> 8
      in
      check (Printf.sprintf "a tile can hardly be seen: %d pixels" n) (n >= enough))
    least
;;

(* People are in front of things without hiding them, enemy or friend. *)
let test_see_through () =
  (* How many of its pixels make a difference, at least. *)
  let things =
    [ (generator 0, 32); (generator View.lamps, 32); (Stairs_up, 20); (Stairs_down, 20);
      (Shelf, 32); (Barricade { planks = View.planks }, 20)
    ]
  in
  List.iter
    (fun someone ->
      List.iter
        (fun (thing, least) ->
          let picture place tile =
            let floors =
              List.init 25 (fun i -> ((i mod 5, (i / 5) - 2), View.Floor))
              |> List.filter (fun (cell, _) -> cell <> place && cell <> (0, 0))
            in
            draw_small (scene (((0, 0), Human) :: ((2, 0), someone) :: (place, tile) :: floors))
          in
          let changed place = differences (picture place Floor) (picture place thing) in
          let compare what place =
            let n = changed place in
            check (Printf.sprintf "seen %s someone: %d of %d" what n least) (n >= least)
          in
          compare "under" (2, 0);
          compare "behind" (2, -1))
        things)
    [ View.Human; Zombie ]
;;

(* Each lamp counts: it tells how the repair goes. *)
let test_lamps () =
  for _ = 1 to 100 do
    let cells = random_cells () in
    let position, _ = List.nth cells (int (List.length cells)) in
    let picture lamps =
      List.map (fun (p, t) -> (p, if p = position then generator lamps else t)) cells
      |> scene
      |> draw_small
    in
    for lamps = 1 to View.lamps do
      check "a lamp can be seen" (differences (picture (lamps - 1)) (picture lamps) >= 1)
    done
  done
;;

(* The heart is felt at the edges, and never hides what is around the player. *)
(* The edges are redder as danger is closer, and at each beat, softly. *)
let test_heartbeat () =
  let cells = List.init 441 (fun i -> (((i mod 21) - 10, (i / 21) - 10), View.Floor)) in
  let try_size (width, height) =
    let draw ?age ?(time = 0.) scene = Picture.draw ?age ~time scene ~width ~height in
    let scene ?(cells = cells) ?moved ?before danger =
      Scene.of_view ?before (view ?moved ~danger cells)
    in
    let calm = draw (scene 0) in
    let red picture ~x ~y =
      let color = Picture.pixel picture ~x ~y in
      color.r - Int.max color.g color.b
    in
    let every f =
      for y = 0 to height - 1 do
        for x = 0 to width - 1 do
          f ~x ~y
        done
      done
    in
    let total picture =
      let total = ref 0 in
      every (fun ~x ~y -> total := !total + red picture ~x ~y - red calm ~x ~y);
      !total
    in
    let times = List.init 20 (fun i -> float i /. 10.) in
    for danger = 1 to View.max_danger do
      let beats = List.map (fun time -> draw ~time (scene danger)) times in
      let weaker = List.map (fun time -> total (draw ~time (scene (danger - 1)))) times in
      let reds = List.map total beats in
      let sum = List.fold_left ( + ) 0 in
      check "stronger" (sum reds > sum weaker * 5 / 4 && sum reds > 0);
      let least = List.fold_left Int.min max_int reds
      and most = List.fold_left Int.max 0 reds in
      check "it beats" (most > least * 3 / 2);
      check "it never stops" (least > 0);
      List.iter
        (fun picture ->
          List.iter
            (fun (x, y) -> check "in every corner" (red picture ~x ~y > red calm ~x ~y + 5))
            [ (0, 0); (width - 1, 0); (0, height - 1); (width - 1, height - 1) ];
          every (fun ~x ~y ->
            let from_middle at size = (float ((2 * at) + 1) /. float size) -. 1. in
            if Float.hypot (from_middle x width) (from_middle y height) < 0.55
            then
              (* More lights fail, but it isn't red. *)
              check
                "the middle is clear"
                (red picture ~x ~y <= Int.max 0 (red calm ~x ~y) + 8)))
        beats
    done;
    (* It comes, changes and goes little by little. *)
    let still = (0, 0) in
    (* Without anything that is lit. *)
    let scene = scene ~cells:[] in
    let calm = draw (scene 0) in
    let total picture =
      let total = ref 0 in
      every (fun ~x ~y -> total := !total + red picture ~x ~y - red calm ~x ~y);
      !total
    in
    let before = scene 0 in
    let comes = scene ~moved:still ~before 3 in
    let goes = scene ~moved:still ~before:comes 0 in
    let at scene age = total (draw ~age scene) in
    let full = at comes Picture.glow_fades
    and half = Picture.glow_fades /. 2. in
    check "comes" (at comes 0. = 0 && at comes half > 0 && at comes half < full);
    check "goes" (at goes 0. = full && at goes half > 0 && at goes half < full);
    check "is gone" (at goes Picture.glow_fades = 0);
    check "not in the next game" (at (scene ~before:comes 0) 0. = 0)
  in
  List.iter try_size [ (80, 46); (120, 80) ]
;;

(* A scent glows softly, only near the edge on its side, moves, and comes and goes. *)
let test_scent () =
  let zombie = [ ((0, 0), View.Zombie) ] in
  let sides =
    [ (View.Left, (-1, 0)); (Right, (1, 0)); (Up_left, (-1, -2)); (Up_right, (1, -2));
      (Down_left, (-1, 2)); (Down_right, (1, 2))
    ]
  in
  let try_size (width, height) =
    let draw ?age ?(time = 0.) scene = Picture.draw ?age ~time scene ~width ~height in
    let smelling ?moved ?before (dx, dy) =
      Scene.of_view ?before (view ?moved ~scent:(Straight, dx, dy) zombie)
    in
    let nothing = Scene.of_view (view zombie) in
    let without = draw nothing in
    (* How much redder each pixel is, and in all. *)
    let glow picture ~x ~y =
      (Picture.pixel picture ~x ~y).r - (Picture.pixel without ~x ~y).r
    in
    let sum f =
      let sum = ref 0. in
      for y = 0 to height - 1 do
        for x = 0 to width - 1 do
          sum := !sum +. f ~x ~y
        done
      done;
      !sum
    in
    let total picture = sum (fun ~x ~y -> float (glow picture ~x ~y)) in
    let from_middle at size = float ((2 * at) + 1 - size) in
    let try_side (arc, towards) time =
      check "the arc" (View.arc_towards ~dx:(fst towards) ~dy:(snd towards) = arc);
      let scene = smelling towards in
      let picture = draw ~time scene in
      let along ~x ~y =
        Float.atan2 (from_middle y height) (from_middle x width) *. 180. /. Float.pi
      in
      let weighted f = sum (fun ~x ~y -> float (glow picture ~x ~y) *. f ~x ~y) in
      let middle_x = weighted (fun ~x ~y:_ -> from_middle x width)
      and middle_y = weighted (fun ~x:_ ~y -> from_middle y height) in
      let turn = Float.atan2 middle_y middle_x *. 180. /. Float.pi in
      let expected =
        match arc with
        | Right -> 0.
        | Down_right -> 60.
        | Down_left -> 120.
        | Left -> 180.
        | Up_left -> 240.
        | Up_right -> 300.
      in
      let apart a = Float.abs (a -. (360. *. Float.round (a /. 360.))) in
      check (Printf.sprintf "on its side: %.0f %.0f" turn expected) (apart (turn -. expected) < 20.);
      let largest = ref 0 in
      for y = 0 to height - 1 do
        for x = 0 to width - 1 do
          let here = glow picture ~x ~y in
          largest := Int.max !largest here;
          if here > 0
          then (
            check "not around" (apart (along ~x ~y -. expected) <= 45.);
            check
              "not in the middle"
              (Float.hypot
                 (from_middle x width /. float width)
                 (from_middle y height /. float height)
               > 0.6));
          (* On a large screen, where there are pixels for it. *)
          if width >= 200 && x > 0 && y > 0
          then
            check
              "soft"
              (abs (here - glow picture ~x:(x - 1) ~y) < 45
               && abs (here - glow picture ~x ~y:(y - 1)) < 45)
        done
      done;
      check (Printf.sprintf "bright enough: %d" !largest) (!largest > 90);
      check "it moves" (differences picture (draw ~time:(time +. 0.5) scene) > 20);
      check
        "little by little"
        (differences picture (draw ~time:(time +. 0.03) scene) * 50 < width * height)
    in
    List.iter (fun side -> List.iter (try_side side) [ 0.; 1.3; 1e6 ]) sides;
    let still = (0, 0) in
    let comes = smelling ~moved:still ~before:nothing (1, 0) in
    let stays = smelling ~moved:still ~before:comes (1, 0) in
    let goes = Scene.of_view ~before:stays (view ~moved:still zombie) in
    let half = Picture.glow_fades /. 2. in
    let at scene age = total (draw ~age scene) in
    let full = at comes Picture.glow_fades in
    check "comes" (at comes 0. = 0. && at comes half > 0. && at comes half < full);
    check "stays" (at stays 0. = full && at stays half = full);
    check "goes" (at goes 0. = full && at goes half > 0. && at goes half < full);
    check "is gone" (at goes Picture.glow_fades = 0. && at goes 100. = 0.);
    let turns = smelling ~moved:still ~before:stays (-1, 0) in
    check "goes elsewhere" (at turns 0. = full && at turns half > 0.);
    let other_game = Scene.of_view ~before:stays (view zombie) in
    check "not in the next game" (at other_game 0. = 0.)
  in
  List.iter try_size [ (80, 46); (200, 100); (60, 90) ]
;;

(* The lab falls apart as time goes by, and its lights stay where they are. *)
let test_lab () =
  let cells = List.init 441 (fun i -> (((i mod 21) - 10, (i / 21) - 10), View.Floor)) in
  let gone scene = Float.round (100. *. Scene.time_gone scene) in
  check "time" (List.for_all (fun n -> gone (scene_later ~time_gone:n cells) = float n) [ 0; 25; 100 ]);
  let late = scene_later ~time_gone:80 cells in
  let next = Scene.of_view ~before:late (view ~moved:(0, 0) ~seconds_left:150 cells) in
  check "another game" (gone next = 0.);
  let average picture channel =
    let sum = ref 0 in
    for y = 0 to height - 1 do
      for x = 0 to width - 1 do
        sum := !sum + channel (Picture.pixel picture ~x ~y)
      done
    done;
    float !sum /. float (width * height)
  in
  let green (c : Theme.color) = c.g
  and red (c : Theme.color) = c.r in
  (match
     List.map
       (fun time_gone -> average (draw (scene_later ~time_gone cells)) green)
       [ 0; 50; 100 ]
   with
   | [ first; middle; last ] ->
     check
       (Printf.sprintf "darker: %.0f %.0f %.0f" first middle last)
       (first > middle && middle > last && first > 1.3 *. last)
   | _ -> assert false);
  let times = List.init 40 (fun i -> float i /. 10.) in
  let alarm = scene_later ~needed:0 ~time_gone:50 cells
  and calm = scene_later ~time_gone:50 cells in
  let redness scene time =
    let picture = Picture.draw ~time scene ~width ~height in
    average picture red /. average picture green
  in
  check
    "red once the exits are open"
    (List.for_all (fun time -> redness alarm time > 1.3 *. redness calm time) times);
  let reds = List.map (redness alarm) times in
  check
    "the alarm turns"
    (List.fold_left Float.max 0. reds > 1.05 *. List.fold_left Float.min 10. reds);
  check "not while waiting"
    (not (Scene.is_alarm_on (Scene.of_view (view ~stage:Waiting ~needed:0 cells))));
  (* Only lights that fail change when nobody moves. *)
  let draw_at time = Picture.draw ~time late ~width ~height in
  let first = draw_at 0. in
  check "the same is the same" (Picture.is_same first (draw_at 0.));
  check
    "some lights flicker"
    (List.exists
       (fun seed ->
         let scene = Scene.of_view (view ~seed cells) in
         let first = Picture.draw ~time:0. scene ~width ~height in
         List.exists
           (fun time ->
             not (Picture.is_same first (Picture.draw ~time scene ~width ~height)))
           times)
       [ 1; 2; 3; 4; 5 ]);
  (* The seed decides where they are, for the whole game. *)
  let of_seed seed =
    let before = Scene.of_view (view ~seed ~seconds_left:100 cells) in
    Scene.of_view ~before (view ~moved:(0, 0) ~seconds_left:50 cells)
  in
  let looks seed = draw (of_seed seed) in
  check "the same for the same seed" (Picture.is_same (looks 7) (looks 7));
  List.iter
    (fun (a, b) ->
      let n = differences (looks a) (looks b) in
      check (Printf.sprintf "seeds matter: %d" n) (n > 500))
    [ (0, 1); (7, 8); (65_534, 65_535); (3, 30_003) ];
  (* Someone else, who started three cells to the right and two down, sees the same. So does
     who is a whole pattern away. *)
  let from place =
    let before = Scene.of_view (view ~seed:5 ~place ~seconds_left:100 cells) in
    draw (Scene.of_view ~before (view ~moved:(0, 0) ~seconds_left:20 cells))
  in
  let alike what a b ~dx ~dy =
    let different = ref 0
    and all = ref 0 in
    for y = 24 to height - 20 do
      for x = (width / 2) + 45 to width - 10 do
        let a = Picture.pixel a ~x ~y
        and b = Picture.pixel b ~x:(x - (6 * dx)) ~y:(y - (4 * dy)) in
        incr all;
        if abs (a.r - b.r) + abs (a.g - b.g) > 8 then incr different
      done
    done;
    check (Printf.sprintf "%s: %d of %d" what !different !all) (!different = 0)
  in
  alike "the same for others" (from ((12 * 4) + 5)) (from ((12 * 6) + 8)) ~dx:3 ~dy:2;
  alike "around the edge" (from ((12 * 9) + 11)) (from 1) ~dx:2 ~dy:1;
  check
    "but not anywhere"
    (differences (from ((12 * 4) + 5)) (from ((12 * 6) + 8)) > 500);
  (* However far they walk, players see the same as who starts where they arrive. The picture
     leaves out what they only remember. *)
  List.iter
    (fun needed ->
      let looks ~place steps =
        let first = Scene.of_view (view ~seed:5 ~place ~needed ~seconds_left:100 cells) in
        let walk before moved =
          Scene.of_view ~before (view ~moved ~needed ~seconds_left:20 cells)
        in
        Picture.draw ~time:1.9 (List.fold_left walk first steps) ~width:100 ~height:60
      in
      for _ = 1 to 5 do
        let x = int 12
        and y = int 10 in
        let steps = List.init 40 (fun _ -> (int 7 - 2, int 7 - 4)) in
        let modulo a b = ((a mod b) + b) mod b in
        let x' = modulo (List.fold_left (fun x (dx, _) -> x + dx) x steps) 12
        and y' = modulo (List.fold_left (fun y (_, dy) -> y + dy) y steps) 10 in
        let a = looks ~place:((12 * y) + x) steps
        and b = looks ~place:((12 * y') + x') [ (0, 0) ] in
        let most = ref 0 in
        for y = 0 to Picture.height a - 1 do
          for x = 0 to Picture.width a - 1 do
            let a = Picture.pixel a ~x ~y
            and b = Picture.pixel b ~x ~y in
            most := List.fold_left Int.max !most [ abs (a.r - b.r); abs (a.g - b.g); abs (a.b - b.b) ]
          done
        done;
        (* Rounding depends on how far they went. *)
        check (Printf.sprintf "the same after a walk, but for %d" !most) (!most <= 1)
      done)
    [ 0; 1 ];
  (* What they remember can be far from them, on any side, if the terminal is large. *)
  List.iter
    (fun (dx, dy) ->
      let walk before _ = Scene.of_view ~before (view ~moved:(dx, dy) ~seconds_left:20 cells) in
      let after = List.fold_left walk (scene cells) (List.init 12 Fun.id) in
      let picture = Picture.draw after ~width:900 ~height:600 in
      let x = 450 - (6 * 11 * dx)
      and y = 300 - (4 * 11 * dy) in
      let color = Picture.pixel picture ~x ~y in
      check "far memories" (color.r + color.g + color.b > 60))
    [ (5, 0); (-5, 0); (0, 5); (0, -5) ];
  (* Far from the lamp of the player. *)
  let after = Scene.of_view ~before:late (view ~moved:(1, 0) ~seconds_left:20 cells) in
  let a = draw late
  and b = draw after in
  for y = (height / 2) - 36 to (height / 2) + 36 do
    for x = (width / 2) + 42 to width - 12 do
      let far (c : Theme.color) (c' : Theme.color) = abs (c.r - c'.r) + abs (c.g - c'.g) in
      check
        "lights and stains stay in place"
        (far (Picture.pixel a ~x ~y) (Picture.pixel b ~x:(x - 6) ~y) <= 8)
    done
  done
;;

let test_unseen_is_dark () =
  let picture = draw (scene []) in
  let dark = Picture.pixel picture ~x:0 ~y:0 in
  let count_lit picture =
    let count = ref 0 in
    for y = 0 to height - 1 do
      for x = 0 to width - 1 do
        if Picture.pixel picture ~x ~y <> dark then incr count
      done
    done;
    !count
  in
  check "nothing seen, nothing drawn" (count_lit picture = 0);
  check "one cell seen, one drawn" (count_lit (draw (scene [ ((2, 3), Floor) ])) = 24)
;;

let test_any_size () =
  let whole = scene [ ((-10, -10), Wall); ((0, 0), Human); ((10, 10), Zombie) ] in
  for width = 1 to 30 do
    for height = -2 to 30 do
      let picture = Picture.draw whole ~width ~height in
      check "too small" (not (Picture.shows picture whole));
      let image = Picture.to_image picture in
      let rows = Int.max 0 height / 2 in
      check "image height" (Notty.I.height image = rows);
      check "image width" (Notty.I.width image = if rows = 0 then 0 else width)
    done
  done;
  check "large enough" (Picture.shows (draw whole) whole)
;;

(* A usual terminal shows all that a player sees with the default settings. *)
let test_usual_terminal () =
  let rules = Result.get_ok (Rules.validate Config.default_game_config) in
  let canvas = Game.canvas () in
  for _ = 1 to 100 do
    let game = Game.start ~rng rules (List.init 10 Fun.id) in
    for id = 0 to 9 do
      let scene = Scene.of_view (Option.get (Game.view game canvas id)) in
      let picture = Picture.draw scene ~width:80 ~height:46 in
      check "80x24 is enough" (Picture.shows picture scene)
    done
  done
;;

(* Where everyone came from, given who was seen before and now. *)
let origins ?(floor = 0) ~moved before now =
  let characters = List.map (fun (position, role) -> (position, (role : View.tile))) in
  let before = scene (((0, 0), View.Human) :: characters before) in
  let now = view ~floor ~moved (((0, 0), Human) :: characters now) in
  Scene.characters (Scene.of_view ~before now)
  |> List.map (fun ({ x; y; from_x; from_y; _ } : Scene.character) ->
    ((x, y), (from_x, from_y)))
  |> List.sort compare
;;

let test_moves () =
  let same what a b = check what (a = List.sort compare b) in
  (* The player goes right: who stands still comes closer, who goes along doesn't. *)
  same
    "player moved"
    (origins
       ~moved:(1, 0)
       [ ((3, 0), Human); ((0, 2), Zombie) ]
       [ ((2, 0), Human); ((0, 2), Zombie) ])
    [ ((0, 0), (-1, 0)); ((2, 0), (2, 0)); ((0, 2), (-1, 2)) ];
  (* One behind the other, both moved: not one that stayed and another that jumped. *)
  same
    "in a line"
    (origins
       ~moved:(0, 0)
       [ ((3, 1), Human); ((4, 1), Human) ]
       [ ((4, 1), Human); ((5, 1), Human) ])
    [ ((0, 0), (0, 0)); ((4, 1), (3, 1)); ((5, 1), (4, 1)) ];
  same
    "infected on the way"
    (origins ~moved:(0, 0) [ ((3, 1), Human) ] [ ((3, 2), Zombie) ])
    [ ((0, 0), (0, 0)); ((3, 2), (3, 1)) ];
  same
    "never cured"
    (origins ~moved:(0, 0) [ ((3, 1), Zombie) ] [ ((3, 2), Human) ])
    [ ((0, 0), (0, 0)); ((3, 2), (3, 2)) ];
  same
    "a lunge"
    (origins ~moved:(0, 0) [ ((3, 1), Zombie) ] [ ((5, 1), Zombie) ])
    [ ((0, 0), (0, 0)); ((5, 1), (3, 1)) ];
  same
    "not by humans"
    (origins ~moved:(0, 0) [ ((3, 1), Human) ] [ ((5, 1), Zombie) ])
    [ ((0, 0), (0, 0)); ((5, 1), (5, 1)) ];
  let nobody_moved = [ ((0, 0), (0, 0)); ((3, 1), (3, 1)) ] in
  let now = [ ((3, 1), View.Human) ] in
  same "too far" (origins ~moved:(0, 0) [ ((3, 3), Human) ] now) nobody_moved;
  same "stairs" (origins ~floor:1 ~moved:(1, 0) [ ((3, 1), Human) ] now) nobody_moved;
  same "missed too much" (origins ~moved:(8, 0) [ ((10, 1), Human) ] now) nobody_moved;
  (* Everyone comes from a cell of their own, a step away at most, or a lunge. *)
  for _ = 1 to 5_000 do
    let some_people () =
      List.init (int 12) (fun _ ->
        ((1 + int 4, int 4), if int 2 = 0 then View.Human else Zombie))
      |> List.sort_uniq (fun (a, _) (b, _) -> compare a b)
    in
    let before = some_people () in
    let after = some_people () in
    let traced = origins ~moved:(0, 0) before after in
    let moved = List.filter (fun (now, from) -> now <> from) traced in
    List.iter
      (fun ((x, y), (from_x, from_y)) ->
        let is_zombie cell people = List.assoc_opt cell people = Some View.Zombie in
        let steps = abs (x - from_x) + abs (y - from_y) in
        check
          "a step"
          (steps = 1
           || (steps = 2
               && (x = from_x || y = from_y)
               && is_zombie (from_x, from_y) before
               && is_zombie (x, y) after));
        check "someone was there" (List.mem_assoc (from_x, from_y) before))
      moved;
    let froms = List.map snd moved in
    check "not twice" (List.length (List.sort_uniq compare froms) = List.length froms)
  done
;;

(* The player stays in the middle of the screen while the ground goes by. *)
let test_gliding () =
  let cells =
    List.init 81 (fun i ->
      let position = ((i mod 9) - 4, (i / 9) - 4) in
      (position, if position = (0, 0) then View.Human else Floor))
  in
  let before = scene cells in
  let after = Scene.of_view ~before (view ~moved:(1, 0) cells) in
  let draw progress = Picture.draw ~progress after ~width ~height in
  let start = draw 0.
  and half = draw 0.5
  and arrived = draw 1. in
  let shirt picture = Picture.pixel picture ~x:(width / 2) ~y:(height / 2) in
  check "the player stays" (shirt start = shirt half && shirt half = shirt arrived);
  check "it moves" (differences start half > 100 && differences half arrived > 100);
  (* All that differs is a column that was seen before, now in the dark. *)
  let still =
    let before = scene [ ((0, 0), Human) ] in
    Picture.draw (Scene.of_view ~before (view ~moved:(1, 0) cells)) ~width ~height
  in
  let left = differences arrived still in
  check "it arrives" (left > 100 && left <= 9 * 24);
  for y = 0 to height - 1 do
    for x = (width / 2) - (4 * 6) to width - 1 do
      check "nothing else" (Picture.pixel arrived ~x ~y = Picture.pixel still ~x ~y)
    done
  done
;;

(* The player stands still while light comes to a cell and leaves others. *)
let test_fading () =
  let wall = ((0, -2), View.Wall)
  and behind = [ ((-1, -2), View.Wall); ((0, -3), Floor) ]
  and gone = ((3, 0), View.Floor)
  and found = ((-3, 0), View.Floor) in
  let me = ((0, 0), View.Human) in
  let before = scene (me :: wall :: gone :: behind) in
  let after = Scene.of_view ~before (view ~moved:(0, 0) [ me; wall; found ]) in
  let pixels ~progress scene (cell_x, cell_y) =
    let picture = Picture.draw ~progress scene ~width ~height in
    let left = ((width - 6) / 2) + (6 * cell_x)
    and top = (height / 2) + (4 * cell_y) in
    List.init 24 (fun i ->
      Picture.pixel picture ~x:(left + (i mod 6)) ~y:(top + (i / 6)))
  in
  let at progress (cell, _) = pixels ~progress after cell in
  let steps cell = List.map (fun progress -> at progress cell) [ 0.; 0.5; 1. ] in
  let light pixels =
    List.fold_left (fun sum { Theme.r; g; b } -> sum + r + g + b) 0 pixels
  in
  let was (cell, _) = pixels ~progress:1. before cell in
  let nowhere = ((5, 3), View.Floor) in
  (match List.map light (steps found) with
   | [ first; half; last ] -> check "comes slowly" (first < half && half < last)
   | _ -> assert false);
  check "from the dark" (at 0. found = at 0. nowhere);
  (match List.map light (steps gone) with
   | [ first; half; last ] -> check "goes slowly" (first > half && half > last)
   | _ -> assert false);
  check "from what it was" (at 0. gone = was gone);
  check "to a memory" (at 1. gone <> at 1. nowhere);
  (* A wall has the same shape when what is around it is no longer seen. *)
  check "walls don't change" (List.for_all (( = ) (was wall)) (steps wall))
;;

(* A walk through real games: what the scene remembers must be what was last seen in each
   place, found here with the positions that the client is never told. *)
let test_memory () =
  let config =
    { Config.default_game_config with max_player_count = 6; staircases_per_floor = 6 }
  in
  let rules = Result.get_ok (Rules.validate config) in
  let canvas = Game.canvas () in
  let compared = ref 0
  and behind = ref 0
  and climbed = ref 0
  and opened = ref 0 in
  for _ = 1 to 30 do
    let game = ref (Game.start ~rng rules (List.init 6 Fun.id)) in
    let known = Hashtbl.create 1000 in
    let scene = ref None
    and from = ref None in
    let look (me : Game.player) =
      let { Level.x = px; y = py; z } = me.pos in
      let view = Option.get (Game.view ?last_seen_from:!from !game canvas 0) in
      if Option.fold !from ~none:false ~some:(fun (from : Level.pos) -> from.z <> z)
      then incr climbed;
      from := Some me.pos;
      let now = Scene.of_view ?before:!scene view in
      scene := Some now;
      let is_open = (View.status view).needed = 0 in
      View.iter view ~f:(fun ~x ~y tile ->
        let key = (px + x, py + y, z) in
        match tile with
        | (Human | Zombie) when (x, y) = (0, 0) ->
          Hashtbl.replace known key (View.status view).under
        | Human | Zombie -> ()
        | Tracks _ -> Hashtbl.replace known key Floor
        | tile -> Hashtbl.replace known key tile);
      for y = -30 to 30 do
        for x = -30 to 30 do
          let expected : Scene.ground option =
            match Hashtbl.find_opt known (px + x, py + y, z) with
            | None -> None
            | Some (Floor | Human | Zombie | Tracks _) -> Some Floor
            | Some Wall -> Some Wall
            | Some Glass -> Some Glass
            | Some Stairs_up -> Some Stairs_up
            | Some Stairs_down -> Some Stairs_down
            | Some (Generator { lamps }) -> Some (Generator { lamps })
            | Some Exit_closed ->
              if is_open then incr opened;
              Some (if is_open then Exit_open else Exit_closed)
            | Some Exit_open -> Some Exit_open
            | Some Daylight -> Some Daylight
            | Some Shelf -> Some Shelf
            | Some (Barricade { planks }) -> Some (Barricade { planks })
          in
          let remembered = Scene.remembered now ~x ~y in
          check "remembers what was seen" (remembered = expected);
          if expected <> None
          then (
            incr compared;
            if Scene.ground now ~x ~y = None then incr behind)
        done
      done
    in
    let rec walk count =
      match List.find_opt (fun (p : Game.player) -> p.id = 0) !game.players with
      | None -> ()
      | Some _ when count = 0 -> ()
      | Some me ->
        look me;
        let hint id = (View.status (Option.get (Game.view !game canvas id))).hint in
        let moves id : Game.move option =
          match hint id with
          | _ when int 4 = 0 -> Some (List.nth [ `Up; `Down; `Left; `Right ] (int 4))
          | None -> None
          | Some (_, dx, dy) ->
            if dy = 0 || (dx <> 0 && int 2 = 0)
            then Some (if dx > 0 then `Right else `Left)
            else Some (if dy > 0 then `Down else `Up)
        in
        game := Game.step !game ~moves ~acts:(fun _ -> int 5 = 0) ~elapsed:0.;
        walk (count - 1)
    in
    walk 100
  done;
  check
    (Printf.sprintf "walks were varied: %d %d %d %d" !compared !behind !climbed !opened)
    (!behind * 2 > !compared && !climbed > 20 && !opened > 20);
  (* What is remembered is drawn, but not like what is seen. *)
  let cells = [ ((-3, 0), View.Floor); ((0, 0), Human); ((3, 0), Wall) ] in
  let before = scene cells in
  let after = Scene.of_view ~before (view ~moved:(0, 0) [ ((0, 0), Human) ]) in
  let again = Scene.of_view ~before (view [ ((0, 0), Human) ]) in
  let count = differences (draw after) (draw again) in
  check "remembered" (count >= 40);
  check "darker" (differences (draw after) (draw before) >= 40);
  check "a new game" (Scene.remembered again ~x:3 ~y:0 = None)
;;

(* What is announced, and what is advised. *)
let test_news () =
  let cells ?(around = []) role = ((0, 0), role) :: around in
  let human = cells View.Human
  and zombie = cells View.Zombie in
  let between before now = News.between (Some (Scene.of_view before)) (Scene.of_view now) in
  let first now = News.between None (Scene.of_view now) in
  let still = (0, 0) in
  let has word text =
    let text = Option.value text ~default:"" in
    let length = String.length word in
    List.exists
      (fun i -> String.sub text i length = word)
      (List.init (Int.max 0 (String.length text - length + 1)) Fun.id)
  in
  check "human" (has "HUMAN" (first (view human)));
  check "zombie" (has "ZOMBIE" (first (view zombie)));
  check "not in the lobby" (first (view ~stage:Waiting human) = None);
  check "when it starts" (has "HUMAN" (between (view ~stage:Waiting human) (view human)));
  check "nothing new" (between (view human) (view ~moved:still human) = None);
  check "caught" (has "caught!" (between (view human) (view ~moved:still zombie)));
  check
    "a catch"
    (has "You caught" (between (view zombie) (view ~moved:still ~catches:1 zombie)));
  check
    "not the same twice"
    (between (view ~catches:1 zombie) (view ~moved:still ~catches:1 zombie) = None);
  check
    "one more"
    (has "1 generator to go" (between (view ~needed:2 human) (view ~moved:still human)));
  check
    "open"
    (has "open" (between (view human) (view ~moved:still ~needed:0 human))
     && has "Stop" (between (view zombie) (view ~moved:still ~needed:0 zombie)));
  let out = view ~stage:Watching human in
  check "out" (has "escaped" (between (view human) out));
  check "someone else to watch" (between out out = None);
  let advice ?under (role : View.tile) around = News.advice (Scene.of_view (view ?under (cells ~around role))) in
  let at_side (tile : View.tile) = [ ((0, 1), tile) ] in
  check "repairing" (advice Human (at_side (generator 2)) = Some "Repairing");
  check "repaired" (advice Human (at_side (generator View.lamps)) = None);
  check
    "no need to any more"
    (News.advice (Scene.of_view (view ~needed:0 (cells ~around:(at_side (generator 2)) Human)))
     = None);
  check "not on the corner" (advice Human [ ((1, 1), generator 2) ] = None);
  check "zombies don't repair" (has "lunges" (advice Zombie (at_side (generator 2))));
  check "shelf" (has "SPACE" (advice Human (at_side Shelf)));
  check "on it" (has "SPACE" (advice ~under:Shelf Human []));
  check "not for zombies" (has "lunges" (advice ~under:Shelf Zombie []));
  let barricade = at_side (Barricade { planks = 1 }) in
  let smell way =
    let cells = cells ~around:[] View.Zombie in
    News.advice (Scene.of_view (view ~scent:(way, 3, 0) cells))
  in
  check "smell" (smell Straight = Some "You smell a human");
  check "smell upstairs" (smell By_stairs_up = Some "You smell a human upstairs");
  check "smell downstairs" (smell By_stairs_down = Some "You smell a human downstairs");
  check "breaking" (has "Breaking" (advice Zombie barricade) && advice Human barricade = None);
  check "light" (has "Safe" (advice ~under:Daylight Human []));
  (* The line and what matters in it fit in 80 columns. *)
  let line ?under ?(needed = 4) ?(countdown = 0) ~hint role around =
    let builder = View.Builder.create ~max_cells:10 in
    View.Builder.start builder ~floor:0;
    View.Builder.add builder ~x:0 ~y:0 (Option.value under ~default:View.Floor);
    View.Builder.take_as_under builder;
    View.Builder.set_status builder Playing ~needed ~danger:0 ~seconds_left:754 ~catches:0 ~countdown;
    (let way, dx, dy = hint in
     View.Builder.set_hint builder way ~dx ~dy);
    List.iter (fun ((x, y), tile) -> View.Builder.add builder ~x ~y tile) (cells ~around role);
    News.status_line (Scene.of_view (View.Builder.finish builder))
  in
  let is what expected line =
    check (Printf.sprintf "%s: %s" what line) (line = expected && Notty.I.(width (string Notty.A.empty line)) < 80)
  in
  is
    "human"
    "12:34 HUMAN, floor 1 | Repair 4 generators: ↗ stairs down | SPACE drops shelf"
    (line ~hint:(By_stairs_down, 1, -1) Human (at_side Shelf));
  is
    "zombie"
    "12:34 ZOMBIE, floor 1 | 1 generator left | Noise: ← stairs up | Breaking it"
    (line ~needed:1 ~hint:(By_stairs_up, -1, 0) Zombie barricade);
  is
    "longest"
    "12:34 ZOMBIE, floor 1 | Exits open | Noise: ↘ stairs down | Lunge in 5 s"
    (line ~needed:0 ~countdown:5 ~hint:(By_stairs_down, 1, 1) Zombie []);
  is
    "way out"
    "12:34 HUMAN, floor 1 | Get out: ↓ | Safe here, out in 4 s"
    (line ~needed:0 ~countdown:4 ~under:Daylight ~hint:(Straight, 0, 1) Human [])
;;

let () =
  test_memory ();
  test_news ();
  test_moves ();
  test_gliding ();
  test_fading ();
  test_nothing_is_hidden ();
  test_see_through ();
  test_lamps ();
  test_heartbeat ();
  test_scent ();
  test_lab ();
  test_unseen_is_dark ();
  test_any_size ();
  test_usual_terminal ();
  print_endline "picture: all checks passed"
;;
