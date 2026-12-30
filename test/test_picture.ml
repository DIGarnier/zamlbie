(* What the player sees must be on the screen: nothing the server sends may be hidden
   by what is drawn in front of it. *)

open Zamlbie

let check what ok = if not ok then failwith what
let rng = Random.State.make [| 25 |]
let int bound = Random.State.int rng bound
(* With so many lamps lit, out of four. *)
let sides_lit count =
  List.fold_left
    (fun (i, lamps) side -> (i + 1, Sides.set lamps side (if i < count then Lit else Dark)))
    (0, Sides.none)
    Sides.all
  |> snd
;;

let generator count = View.Generator { lamps = sides_lit count }
let working = generator 4

let tiles =
  [ View.Floor; Wall; Glass; Stairs_up; Stairs_down; Human; Zombie; Exit_closed; Exit_open;
    Daylight; generator 0; working; Shelf;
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
  ?stairs
  ?noise
  ?task
  cells
  =
  let builder = View.Builder.create () in
  View.Builder.start builder ~floor;
  View.Builder.set_status builder stage ~needed ~danger ~seconds_left ~catches ~countdown;
  View.Builder.add builder ~x:0 ~y:0 under;
  View.Builder.set_elsewhere builder ~seed ~place;
  Option.iter (fun (dx, dy) -> View.Builder.set_moved builder ~dx ~dy) moved;
  Option.iter (fun (way, dx, dy) -> View.Builder.set_scent builder way ~dx ~dy) scent;
  Option.iter (fun (x, y) -> View.Builder.set_stairs builder ~x ~y) stairs;
  Option.iter (fun (way, dx, dy) -> View.Builder.set_noise builder way ~dx ~dy) noise;
  (match (task : View.task option) with
   | None -> ()
   | Some task -> View.Builder.set_task builder (Repair.encode_task task));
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

(* What a player would see, to compare it with others. *)
module Shot : sig
  type t

  val draw
    :  ?progress:float
    -> ?age:float
    -> ?time:float
    -> Scene.t
    -> width:int
    -> height:int
    -> t

  val width : t -> int
  val height : t -> int

  (* Square pixels: there are two of them in a character, one over the other. *)
  val pixel : t -> x:int -> y:int -> Theme.color

  (* A quarter of a character, as the terminal shows it. *)
  val quarter : t -> x:int -> y:int -> Color.t
  val is_same : t -> t -> bool
  val is_whole : t -> bool
end = struct
  type t =
    { width : int;
      height : int;
      colors : Color.t array;  (** Two for each pixel. *)
      quarters : Color.t array;
      is_whole : bool
    }

  (* The same ones each time, as the client does: nothing must be left from before. *)
  let picture = Picture.create ()
  let display = Display.create ()

  let draw ?progress ?age ?time scene ~width ~height =
    Picture.draw picture ?progress ?age ?time scene ~columns:width ~height;
    let height = Picture.height picture in
    Display.clear display ~columns:width ~rows:(height / 2);
    Picture.show picture display;
    let color i = Picture.get picture ~x:(i mod (2 * width)) ~y:(i / (2 * width))
    and quarter i =
      let x = i mod (2 * width)
      and y = i / (2 * width) in
      let character = Display.get display ~x:(x / 2) ~y:(y / 2) in
      Display.Character.quarter character ((2 * (y mod 2)) + (x mod 2))
    in
    { width;
      height;
      colors = Array.init (2 * width * height) color;
      quarters = Array.init (4 * width * (height / 2)) quarter;
      is_whole = Picture.is_whole picture scene
    }
  ;;

  let width t = t.width
  let height t = t.height

  let pixel t ~x ~y =
    let i = 2 * ((y * t.width) + x) in
    let mean channel = (channel t.colors.(i) + channel t.colors.(i + 1) + 1) / 2 in
    { Theme.r = mean Color.red; g = mean Color.green; b = mean Color.blue }
  ;;

  let quarter t ~x ~y = t.quarters.((y * 2 * t.width) + x)
  let is_same a b = a = b
  let is_whole t = t.is_whole
end

let draw scene = Shot.draw scene ~width ~height

(* Enough for a few cells around the player. *)
let draw_small scene = Shot.draw scene ~width:70 ~height:50

(* How many pixels anyone would say are different. There are 24 of them in a cell. *)
let differences a b =
  let count = ref 0 in
  for y = 0 to Shot.height a - 1 do
    for x = 0 to (2 * Shot.width a) - 1 do
      let a = Shot.quarter a ~x ~y
      and b = Shot.quarter b ~x ~y in
      let apart channel = abs (channel a - channel b) in
      if apart Color.red + apart Color.green + apart Color.blue >= 24 then incr count
    done
  done;
  (!count + 1) / 2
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

let test_nothing_is_hidden ~part () =
  (* For each part to try others. *)
  for _ = 1 to part * 1_000_000 do
    ignore (Random.State.bits rng : int)
  done;
  let least = Hashtbl.create 50 in
  for _ = 1 to 175 do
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
      Shot.draw ~time scene ~width:70 ~height:50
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
    [ (generator 0, 32); (working, 32); (Stairs_up, 20); (Stairs_down, 20);
      (Shelf, 20); (Barricade { planks = View.planks }, 20)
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
          let compare what place least =
            let n = changed place in
            check (Printf.sprintf "seen %s someone: %d of %d" what n least) (n >= least)
          in
          compare "under" (2, 0) least;
          (* Those in front of stairs hide more of them: they must not seem to be on them. *)
          let is_stairs = thing = View.Stairs_up || thing = Stairs_down in
          compare "behind" (2, -1) (if is_stairs then 14 else least))
        things)
    [ View.Human; Zombie ]
;;

(* Those in front of stairs are not see-through, or they would seem to be on them. *)
let test_in_front_of_stairs () =
  let shown behind =
    let picture = draw_small (scene [ ((0, 0), Human); ((0, -1), behind) ]) in
    List.concat_map
      (fun x -> List.map (fun y -> Shot.quarter picture ~x ~y) [ 21; 22; 23 ])
      [ 68; 69; 70; 71 ]
  in
  let changes tile = shown tile <> shown Floor in
  check "a generator shows" (changes (generator 0));
  check "stairs don't" (not (changes Stairs_up || changes Stairs_down))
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
    for lamps = 1 to 4 do
      check "a lamp can be seen" (differences (picture (lamps - 1)) (picture lamps) >= 1)
    done
  done
;;

(* The heart is felt at the edges, and never hides what is around the player. *)
(* The edges are redder as danger is closer, and at each beat, softly. *)
let test_heartbeat () =
  let cells = List.init 441 (fun i -> (((i mod 21) - 10, (i / 21) - 10), View.Floor)) in
  let try_size (width, height) =
    let draw ?age ?(time = 0.) scene = Shot.draw ?age ~time scene ~width ~height in
    let scene ?(cells = cells) ?moved ?before danger =
      Scene.of_view ?before (view ?moved ~danger cells)
    in
    let calm = draw (scene 0) in
    let red picture ~x ~y =
      let color = Shot.pixel picture ~x ~y in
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
    let full = at comes Glow.fades
    and half = Glow.fades /. 2. in
    check "comes" (at comes 0. = 0 && at comes half > 0 && at comes half < full);
    check "goes" (at goes 0. = full && at goes half > 0 && at goes half < full);
    check "is gone" (at goes Glow.fades = 0);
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
    let draw ?age ?(time = 0.) scene = Shot.draw ?age ~time scene ~width ~height in
    let smelling ?moved ?before (dx, dy) =
      Scene.of_view ?before (view ?moved ~scent:(Straight, dx, dy) zombie)
    in
    let nothing = Scene.of_view (view zombie) in
    let without = draw nothing in
    (* How much redder each pixel is, and in all. *)
    let glow picture ~x ~y =
      (Shot.pixel picture ~x ~y).r - (Shot.pixel without ~x ~y).r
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
    let half = Glow.fades /. 2. in
    let at scene age = total (draw ~age scene) in
    let full = at comes Glow.fades in
    check "comes" (at comes 0. = 0. && at comes half > 0. && at comes half < full);
    check "stays" (at stays 0. = full && at stays half = full);
    check "goes" (at goes 0. = full && at goes half > 0. && at goes half < full);
    check "is gone" (at goes Glow.fades = 0. && at goes 100. = 0.);
    let turns = smelling ~moved:still ~before:stays (-1, 0) in
    check "goes elsewhere" (at turns 0. = full && at turns half > 0.);
    let other_game = Scene.of_view ~before:stays (view zombie) in
    check "not in the next game" (at other_game 0. = 0.)
  in
  List.iter try_size [ (80, 46); (200, 100); (60, 90) ]
;;

(* The staircase to take glows, even in the dark: around it and nowhere else. *)
let test_glowing_stairs () =
  let zombie = [ ((0, 0), View.Zombie) ] and still = (0, 0) in
  let width = 120 and height = 70 in
  let draw ?age ?(time = 0.) scene = Shot.draw ?age ~time scene ~width ~height in
  let without = Scene.of_view (view zombie) in
  let dark = draw without in
  let light ?(right = 0) picture (cell_x, cell_y) =
    let x = ((width - 6) / 2) + (6 * cell_x) + 3 + right
    and y = (height / 2) + (4 * cell_y) + 2 in
    (Shot.pixel picture ~x ~y).b - (Shot.pixel dark ~x ~y).b
  in
  List.iter
    (fun ((x, y) as place) ->
      let comes = Scene.of_view ~before:without (view ~moved:still ~stairs:place zombie) in
      let shines ?age ?time scene at = light (draw ?age ?time scene) at in
      List.iter
        (fun time ->
          (* Steps, and a ring around them. *)
          let here = shines ~time comes place
          and between = light ~right:4 (draw ~time comes) place
          and ring = light ~right:7 (draw ~time comes) place in
          check
            (Printf.sprintf "it glows: %d %d %d" here between ring)
            (here > between + 30 && ring > between + 30);
          List.iter
            (fun (dx, dy) -> check "only there" (shines ~time comes (x + dx, y + dy) = 0))
            [ (3, 0); (-3, 0); (0, 3); (0, -3) ])
        [ 0.; 0.4; 0.75; 1e6 ];
      check "it breathes" (shines ~time:0.75 comes place > shines ~time:0. comes place + 20);
      check "comes" (shines ~age:0. comes place = 0);
      (* It stays where it is as they walk. *)
      let next = (x - 1, y) in
      let stays = Scene.of_view ~before:comes (view ~moved:(1, 0) ~stairs:next zombie) in
      check "stays" (shines ~age:0. stays next = shines stays next && shines stays next > 30);
      let goes = Scene.of_view ~before:stays (view ~moved:still zombie) in
      check "goes" (shines ~age:0. goes next > 30 && shines goes next = 0);
      let upstairs = Scene.of_view ~before:stays (view ~floor:1 ~moved:still zombie) in
      check "not on another floor" (shines ~age:0. upstairs next = 0))
    [ (4, 0); (-5, 3); (3, -4) ]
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
        sum := !sum + channel (Shot.pixel picture ~x ~y)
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
    let picture = Shot.draw ~time scene ~width ~height in
    average picture red /. average picture green
  in
  check
    "red once the exits are open"
    (List.for_all (fun time -> redness alarm time > 1.3 *. redness calm time) times);
  let reds = List.map (redness alarm) times in
  check
    "the alarm turns"
    (List.fold_left Float.max 0. reds > 1.05 *. List.fold_left Float.min 10. reds);
  check "not before"
    (not (Scene.is_alarm_on (Scene.of_view (view ~needed:1 cells))));
  (* Only lights that fail change when nobody moves. *)
  let draw_at time = Shot.draw ~time late ~width ~height in
  let first = draw_at 0. in
  check "the same is the same" (Shot.is_same first (draw_at 0.));
  check
    "some lights flicker"
    (List.exists
       (fun seed ->
         let scene = Scene.of_view (view ~seed cells) in
         let first = Shot.draw ~time:0. scene ~width ~height in
         List.exists
           (fun time ->
             not (Shot.is_same first (Shot.draw ~time scene ~width ~height)))
           times)
       [ 1; 2; 3; 4; 5 ]);
  (* The seed decides where they are, for the whole game. *)
  let of_seed seed =
    let before = Scene.of_view (view ~seed ~seconds_left:100 cells) in
    Scene.of_view ~before (view ~moved:(0, 0) ~seconds_left:50 cells)
  in
  let looks seed = draw (of_seed seed) in
  check "the same for the same seed" (Shot.is_same (looks 7) (looks 7));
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
        let a = Shot.pixel a ~x ~y
        and b = Shot.pixel b ~x:(x - (6 * dx)) ~y:(y - (4 * dy)) in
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
        Shot.draw ~time:1.9 (List.fold_left walk first steps) ~width:100 ~height:60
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
        for y = 0 to Shot.height a - 1 do
          for x = 0 to Shot.width a - 1 do
            let a = Shot.pixel a ~x ~y
            and b = Shot.pixel b ~x ~y in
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
      let picture = Shot.draw after ~width:900 ~height:600 in
      let x = 450 - (6 * 11 * dx)
      and y = 300 - (4 * 11 * dy) in
      let color = Shot.pixel picture ~x ~y in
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
        (far (Shot.pixel a ~x ~y) (Shot.pixel b ~x:(x - 6) ~y) <= 8)
    done
  done
;;

let test_unseen_is_dark () =
  let picture = draw (scene []) in
  let dark = Shot.pixel picture ~x:0 ~y:0 in
  let count_lit picture =
    let count = ref 0 in
    for y = 0 to height - 1 do
      for x = 0 to width - 1 do
        if Shot.pixel picture ~x ~y <> dark then incr count
      done
    done;
    !count
  in
  (* The sides of a cell fade into the dark. *)
  let is_one_cell what lit =
    check (Printf.sprintf "%s: %d" what lit) (lit >= 12 && lit <= 24)
  in
  let under = count_lit picture in
  is_one_cell "nothing seen but what is under the player" under;
  is_one_cell "one more seen, one drawn" (count_lit (draw (scene [ ((2, 3), Floor) ])) - under)
;;

let test_any_size () =
  let whole = scene [ ((-10, -10), Wall); ((0, 0), Human); ((10, 10), Zombie) ] in
  for width = 1 to 30 do
    for height = -2 to 30 do
      let picture = Shot.draw whole ~width ~height in
      check "too small" (not (Shot.is_whole picture));
      check "size" (Shot.width picture = width && Shot.height picture = Int.max 0 height)
    done
  done;
  check "large enough" (Shot.is_whole (draw whole))
;;

(* A smaller terminal shows the middle of what a larger one does, up to its sides. *)
let test_crop () =
  for _ = 1 to 60 do
    let cells = random_cells () in
    let before = scene (random_cells ()) in
    let moved = (int 3 - 1, int 3 - 1) in
    let after = Scene.of_view ~before (view ~moved cells) in
    let progress = float (int 5) /. 4. in
    let small_width = 2 * (1 + int 40)
    and small_height = 4 * int 15 in
    let large = Shot.draw ~progress after ~width ~height
    and small = Shot.draw ~progress after ~width:small_width ~height:small_height in
    for y = 0 to small_height - 1 do
      for x = 0 to small_width - 1 do
        let x' = x + ((width - small_width) / 2)
        and y' = y + ((height - small_height) / 2) in
        check "the same in the middle" (Shot.pixel small ~x ~y = Shot.pixel large ~x:x' ~y:y')
      done
    done
  done
;;

(* It changes little by little from one place to the next, and is never too weak. *)
let test_light_is_smooth () =
  let lighting = Lighting.create () in
  let largest = ref 0. in
  for _ = 1 to 40 do
    let scene =
      let before = Scene.of_view (view ~seed:(int 65_536) ~place:(int 120) ~seconds_left:100 []) in
      Scene.of_view ~before (view ~moved:(0, 0) ~seconds_left:(int 100) [])
    in
    Lighting.update lighting scene ~time:(float (int 100) /. 7.) ~player:#(0., 0.);
    let across = Scene.reach * Cells.width
    and down = Scene.reach * Cells.height in
    let light x y = Unboxed.to_float (Lighting.brightness lighting ~x ~y) in
    for y = -down to down do
      for x = -across to across do
        let here = light x y in
        check "never dark" (here >= 0.4 && here <= 1.2);
        (* A step down is as long as two across. *)
        largest
        := List.fold_left
             Float.max
             !largest
             [ Float.abs (light (x + 2) y -. here); Float.abs (light x (y + 1) -. here) ]
      done
    done
  done;
  check (Printf.sprintf "light changes by %.3f at most" !largest) (!largest < 0.17)
;;

(* A usual terminal shows all that a player sees with the default settings. *)
let test_usual_terminal () =
  let rules = Result.get_ok (Rules.validate Config.default_game_config) in
  let canvas = Game.canvas () in
  for _ = 1 to 100 do
    let game = Game.start ~rng rules (List.init 10 Fun.id) in
    for id = 0 to 9 do
      let scene = Scene.of_view (Option.get (Game.view game canvas id)) in
      let picture = Shot.draw scene ~width:80 ~height:46 in
      check "80x24 is enough" (Shot.is_whole picture)
    done
  done
;;

(* Where everyone came from, given who was seen before and now. *)
(* Another game in the same lab, which takes long to draw. *)
let lab = scene [ ((0, 0), Human) ]

let origins ?(floor = 0) ~moved before now =
  let characters = List.map (fun (position, role) -> (position, (role : View.tile))) in
  let before =
    Scene.of_view ~before:lab (view (((0, 0), View.Human) :: characters before))
  in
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
  let draw progress = Shot.draw ~progress after ~width ~height in
  let start = draw 0.
  and half = draw 0.5
  and arrived = draw 1. in
  let shirt picture = Shot.pixel picture ~x:(width / 2) ~y:(height / 2) in
  (* The light changes a little on the way. *)
  let is_alike (a : Theme.color) (b : Theme.color) =
    abs (a.r - b.r) <= 8 && abs (a.g - b.g) <= 8 && abs (a.b - b.b) <= 8
  in
  check
    "the player stays"
    (is_alike (shirt start) (shirt half) && is_alike (shirt half) (shirt arrived));
  check "it moves" (differences start half > 100 && differences half arrived > 100);
  (* All that differs is a column that was seen before, now in the dark, and the side of the
     next one, that fades into it. *)
  let still =
    let before = scene [ ((0, 0), Human) ] in
    Shot.draw (Scene.of_view ~before (view ~moved:(1, 0) cells)) ~width ~height
  in
  let left = differences arrived still in
  check (Printf.sprintf "it arrives: %d" left) (left > 100 && left <= 9 * 24 * 4 / 3);
  for y = 0 to height - 1 do
    for x = (width / 2) - (3 * 6) to width - 1 do
      check "nothing else" (Shot.pixel arrived ~x ~y = Shot.pixel still ~x ~y)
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
    let picture = Shot.draw ~progress scene ~width ~height in
    let left = ((width - 6) / 2) + (6 * cell_x)
    and top = (height / 2) + (4 * cell_y) in
    List.init 24 (fun i ->
      Shot.pixel picture ~x:(left + (i mod 6)) ~y:(top + (i / 6)))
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
  (* A wall has the same shape when what is around it is no longer seen: it only gets darker
     on those sides, here the left and the back. *)
  List.iter
    (fun pixels ->
      List.iteri
        (fun i ((now : Theme.color), (before : Theme.color)) ->
          let is_there = i >= 6 && i mod 6 >= 3 in
          let is_fine = now.g <= before.g && ((not is_there) || now.g >= before.g - 8) in
          check "walls don't change" is_fine)
        (List.combine pixels (was wall)))
    (steps wall)
;;

(* Where people can walk is lighter than what is in their way, seen or remembered. *)
let test_ways () =
  for floor = 0 to 7 do
    let me = ((0, 0), View.Human) in
    let row y tile = List.init 9 (fun i -> ((i - 4, y), tile)) in
    let is_door (cell, _) = cell = (3, 2) in
    let cells =
      (me :: ((3, 2), View.Floor) :: List.filter (fun (cell, _) -> cell <> (0, 0)) (row 0 View.Floor))
      @ row (-2) View.Wall
      @ row (-1) View.Wall
      @ row 1 View.Floor
      @ List.filter (fun cell -> not (is_door cell)) (row 2 View.Wall)
      @ row 3 View.Floor
    in
    let before = scene ~floor cells in
    let after = Scene.of_view ~before (view ~floor ~moved:(0, 0) [ me ]) in
    List.iter
      (fun (what, scene) ->
        let picture = draw scene in
        let light (cell_x, cell_y) =
          let left = ((width - 6) / 2) + (6 * cell_x)
          and top = (height / 2) + (4 * cell_y) in
          List.init 24 (fun i ->
            let { Theme.r; g; b } = Shot.pixel picture ~x:(left + (i mod 6)) ~y:(top + (i / 6)) in
            r + g + b)
          |> List.fold_left ( + ) 0
        in
        let compare_ name cell other =
          check
            (Printf.sprintf "%s, %s, floor %d: %d for %d" name what floor (light cell) (light other))
            (light cell * 10 < light other * 7)
        in
        List.iter
          (fun x ->
            compare_ "a wall in front" (x, -1) (x, 1);
            compare_ "the top of one" (x, -2) (x, 1))
          [ -2; -1; 1; 2 ];
        check "a way through" (light (3, 2) * 10 > light (3, 1) * 8))
      [ ("seen", before); ("remembered", after) ]
  done
;;

(* A block in the middle of a room stands on the floor: it isn't a hole in it. And walls take
   nothing from the cells next to them, even in the corners of rooms. *)
let test_blocks () =
  let me = ((0, 0), View.Human) in
  let around f =
    List.concat_map
      (fun y -> List.filter_map (fun x -> if (x, y) = (0, 0) then None else Some ((x, y), f x y))
                  [ -4; -3; -2; -1; 0; 1; 2; 3; 4 ])
      [ -3; -2; -1; 0; 1; 2; 3 ]
  in
  let light_at picture ~cell:(cell_x, cell_y) dx dy =
    let left = ((width - 6) / 2) + (6 * cell_x)
    and top = (height / 2) + (4 * cell_y) in
    let { Theme.r; g; b } = Shot.pixel picture ~x:(left + dx) ~y:(top + dy) in
    r + g + b
  in
  for floor = 0 to 3 do
    List.iter
      (fun ((_, y) as cell) ->
        let is_block x' y' = (x', y') = cell in
        let cells = me :: around (fun x' y' -> if is_block x' y' then View.Wall else Floor) in
        let seen = scene ~floor cells in
        let later before = Scene.of_view ~before (view ~floor ~moved:(0, 0) [ me ]) in
        let bare = scene ~floor (me :: around (fun _ _ -> View.Floor)) in
        List.iter
          (fun (scene, without) ->
            let at = light_at (draw scene) ~cell in
            (* From the top of it to the floor in front, in the middle. *)
            let top = at 3 1
            and rim = at 3 2
            and front = at 3 3
            and shadow = at 3 4
            and ground = light_at (draw without) ~cell 3 4 in
            let rises = Printf.sprintf "floor %d, %d: %d %d %d %d %d" floor y top rim front shadow ground in
            check ("its edge catches the light, " ^ rises) (rim * 4 > top * 5);
            check ("its front is dark, " ^ rises) (front * 10 < rim * 7);
            check ("it has a shadow, " ^ rises) (shadow * 10 < ground * 8 && shadow > front))
          [ (seen, bare); (later seen, later bare) ])
      [ (2, 1); (-3, -1); (3, -2) ];
    let room = me :: around (fun x y -> if abs x > 2 || abs y > 2 then View.Wall else Floor) in
    let picture = draw (scene ~floor room) in
    List.iter
      (fun ((x, y) as cell) ->
        let dark = ref 0 in
        for dy = 0 to 3 do
          for dx = 0 to 5 do
            let here = light_at picture ~cell dx dy
            and wall = light_at picture ~cell:(x + Int.compare x 0, y) 3 dy in
            if here * 10 < wall * 13 then incr dark
          done
        done;
        (* There is a shadow along the wall. *)
        check (Printf.sprintf "the corner is floor: %d pixels are not" !dark) (!dark <= 8))
      [ (-2, -2); (2, -2); (-2, 2); (2, 2) ]
  done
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
    and from = ref None
    (* What all of them know. *)
    and scenes = Hashtbl.create 6
    and places = Hashtbl.create 6 in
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
        | (Human | Zombie | Blind_zombie) when (x, y) = (0, 0) ->
          Hashtbl.replace known key (View.status view).under
        | Human | Zombie | Blind_zombie -> ()
        | Tracks _ -> Hashtbl.replace known key Floor
        | tile -> Hashtbl.replace known key tile);
      for y = -30 to 30 do
        for x = -30 to 30 do
          let expected : Scene.ground option =
            match Hashtbl.find_opt known (px + x, py + y, z) with
            | None -> None
            | Some
                (Floor | Human | Zombie | Blind_zombie | Tracks _ | Fuse_light | Flare_light)
              -> Some Floor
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
        let views =
          List.map
            (fun ({ id; pos; _ } : Game.player) ->
              let last_seen_from = Hashtbl.find_opt places id in
              let view = Option.get (Game.view ?last_seen_from !game canvas id) in
              Hashtbl.replace places id pos;
              Hashtbl.replace scenes id
                (Scene.of_view ?before:(Hashtbl.find_opt scenes id) view);
              (id, view))
            !game.players
        in
        let repairs = List.map (fun (id, view) -> (id, Repairer.next view)) views in
        let moves id : Game.move option =
          match List.assoc id repairs with
          | Some (Go move) -> Some move
          | Some Stay -> None
          | _ when int 4 = 0 -> Some (List.nth [ `Up; `Down; `Left; `Right ] (int 4))
          | _ ->
            let scene = Hashtbl.find scenes id in
            let is_staircase (_, x, y) =
              match Scene.ground scene ~x ~y with
              | Some (Stairs_up | Stairs_down) -> true
              | _ -> false
            in
            (* One of them is curious about other floors. *)
            (match List.find_opt is_staircase Explorer.steps with
             | Some (move, _, _) when id = 0 && int 3 = 0 -> Some move
             | Some _ | None -> Explorer.next ~rng scene)
        in
        let acts id = int 5 = 0 || List.assoc id repairs = Some Pull
        and panels id =
          match List.assoc id repairs with
          | Some (Put panel) -> Some panel
          | _ -> None
        in
        game := Game.step !game ~moves ~acts ~panels ~elapsed:0.;
        walk (count - 1)
    in
    walk 160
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
  (* These are two cells on their own, and their sides fade. *)
  check (Printf.sprintf "remembered: %d" count) (count >= 24);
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
  check "nothing new" (between (view human) (view ~moved:still human) = None);
  check "caught" (has "Caught!" (between (view human) (view ~moved:still zombie)));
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
  let labels ?stage ?needed cells = News.labels (Scene.of_view (view ?stage ?needed cells)) in
  let said labels = List.map snd labels in
  check "what a human reads" (List.mem "Fix 2" (said (labels ~needed:2 human)));
  check "when to run" (List.mem (News.Way_out, "Get out") (labels ~needed:0 human));
  check "what a zombie reads"
    (List.mem (News.Danger, "Zombie") (labels zombie)
     && List.mem "2 to fix" (said (labels ~needed:2 zombie))
     && List.mem "Exits open" (said (labels ~needed:0 zombie)));
  List.iter
    (fun cells ->
      check "short enough for a phone"
        (List.fold_left (fun sum word -> sum + String.length word) 0 (said (labels cells)) <= 27))
    [ human; zombie ];
  let out = view ~stage:Watching human in
  check "out" (has "escaped" (between (view human) out));
  check "someone else to watch" (between out out = None);
  let panel = Panel.make rng `Wires in
  let at task = view ~moved:(0, 0) ~task (cells Human ~around:[ ((0, 1), generator 2) ]) in
  let board =
    let there = Board.next Board.none (Some panel) ~now:0. in
    fst (Board.obey there Act ~now:0.)
  in
  let leave board task =
    News.between ~board (Some (Scene.of_view (at (Panel panel)))) (Scene.of_view (at task))
  in
  let turned = fst (Option.get (Board.press board 4 ~now:0.)) in
  check "it scrambled" (has "scrambled" (leave turned No_task));
  check "in front of them" (has "scrambled" (leave turned (Panel (Panel.another rng panel))));
  check "still at it" (leave turned (Panel (Panel.press panel 4)) = None);
  check "they only looked" (leave board No_task = None);
  let solved =
    List.fold_left
      (fun board i -> fst (Option.get (Board.press board i ~now:0.)))
      board
      (Panel.solution panel)
  in
  check "they did it" (leave solved No_task = None);
  let advice ?under (role : View.tile) around = News.advice (Scene.of_view (view ?under (cells ~around role))) in
  let at_side (tile : View.tile) = [ ((0, 1), tile) ] in
  check "nothing on this side"
    (advice Human (at_side (generator 2)) = Some "Dark: below, left");
  (* Panels come in pairs: they say which one is left, or both. *)
  let left (sides : (Sides.side * Sides.lamp) list) =
    let lamps = List.fold_left (fun t (side, lamp) -> Sides.set t side lamp) Sides.none sides in
    advice Human (at_side (Generator { lamps }))
  in
  check "above" (left [ (Up, Dark); (Down, Lit) ] = Some "Fix the panel above");
  check "below" (left [ (Up, Lit); (Down, Dark) ] = Some "Fix the panel below");
  check "left" (left [ (Left, Dark); (Right, Lit) ] = Some "Fix the left panel");
  check "right" (left [ (Left, Lit); (Right, Dark) ] = Some "Fix the right panel");
  check
    "both"
    (left [ (Left, Dark); (Right, Dark) ] = Some "Fix left and right"
     && left [ (Up, Dark); (Down, Dark) ] = Some "Fix above and below");
  check "repaired" (advice Human (at_side working) = None);
  check
    "no need to any more"
    (News.advice (Scene.of_view (view ~needed:0 (cells ~around:(at_side (generator 2)) Human)))
     = None);
  let doing ?(around = []) task =
    Scene.of_view (view ~task (cells ~around:(around @ at_side (generator 2)) Human))
  in
  let breaker = doing (Breaker Idle) ~around:[ ((1, 0), Shelf) ] in
  check "the breaker first" (News.action breaker = Some Pull_breaker);
  check "how to pull it" (has "SPACE pulls" (News.advice breaker));
  check "not to leave" (has "Stay" (News.advice (doing (Breaker (Mine 50)))));
  check "unless it is another" (has "Someone else" (News.advice (doing (Breaker (Theirs 50)))));
  let plan ?(board = Board.none) scene = News.plan scene ~board ~now:0. in
  check "its plan" (plan breaker = Some (Breakers { lamps = sides_lit 2; side = Up; pull = Idle }));
  (* It shows what it is made of, where one is in it, and each press. *)
  let shown plan =
    let display = Display.create () in
    Display.clear display ~columns:80 ~rows:24;
    Plan.draw display plan;
    List.init (80 * 24) (fun i -> Display.get display ~x:(i mod 80) ~y:(i / 80))
  in
  List.iter
    (fun kind ->
      let panel = Panel.make rng kind in
      let scene = doing (Panel panel) ~around:[ ((1, 0), Shelf) ] in
      check "the panel first" (News.action scene = Some Open_panel);
      check "how to open it" (has "SPACE opens" (News.advice scene));
      let board = Board.next Board.none (Some panel) ~now:0. in
      check "only once it is open" (plan ~board scene = None);
      check
        "not when it is for the flare"
        (let same, command = Board.obey ~opens:false board Act ~now:0. in
         command = Some Act && not (Board.is_open same));
      let board, _ = Board.obey board Act ~now:0. in
      check
        "nor once it is open"
        (snd (Board.obey ~opens:false board Act ~now:0.) <> Some Act);
      check "the panel" (plan ~board scene = Some (Panel { panel; cursor = Some 4 }));
      let picture ?cursor panel = shown (Panel { panel; cursor }) in
      for i = 0 to 8 do
        check "a press is seen" (picture panel <> picture (Panel.press panel i));
        check "so is the cursor" (picture panel <> picture ~cursor:i panel)
      done)
    [ `Wires ];
  check "nothing else" (plan (doing No_task) = None);
  let breakers ?(pull = Repair.Idle) side = shown (Breakers { lamps = sides_lit 2; side; pull }) in
  let pulls = Repair.[ Idle; Mine 50; Mine 75; Mine 100; Theirs 50 ] in
  let pictures = List.map (fun pull -> breakers ~pull Up) pulls in
  check "how far it is, and whose" (List.length (List.sort_uniq compare pictures) = 5);
  check "where one is" (breakers Up <> breakers Left);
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
  check "not for zombies" (has "keeps you out" (advice Zombie (at_side Daylight)));
  let zombie = cells ~around:[] View.Zombie in
  let noise way = News.noise (Scene.of_view (view ~noise:way zombie)) in
  check "what they heard" (noise (Straight, -1, 0) = Some ("Noise ←", (-1, 0)));
  check "on another floor"
    (noise (By_stairs_up, 1, 0) = Some ("Noise\nFloor 2 →", (1, 0))
     && noise (By_stairs_down, 0, 1) = Some ("Noise\nFloor 0 ↓", (0, 1)));
  check "nothing to hear" (News.noise (Scene.of_view (view zombie)) = None);
  check "a shut exit" (advice Human [ ((0, 1), Exit_closed) ] = Some "Exit shut: fix 1");
  (* The line and what matters in it fit in 80 columns. *)
  let line ?under ?(needed = 4) ?(countdown = 0) ?noise role around =
    let builder = View.Builder.create () in
    View.Builder.start builder ~floor:0;
    View.Builder.add builder ~x:0 ~y:0 (Option.value under ~default:View.Floor);
      View.Builder.set_status builder Playing ~needed ~danger:0 ~seconds_left:754 ~catches:0 ~countdown;
    Option.iter (fun (way, dx, dy) -> View.Builder.set_noise builder way ~dx ~dy) noise;
    List.iter (fun ((x, y), tile) -> View.Builder.add builder ~x ~y tile) (cells ~around role);
    News.status_line (Scene.of_view (View.Builder.finish builder))
  in
  let is what expected line =
    let letters = Seq.length (Seq.filter (fun c -> Char.code c land 0xc0 <> 0x80) (String.to_seq line)) in
    check (Printf.sprintf "%s: %s" what line) (line = expected && letters < 80)
  in
  is
    "human"
    "12:34 HUMAN, floor 1 | Repair 4 generators | SPACE blocks zombies"
    (line Human (at_side Shelf));
  is
    "zombie"
    "12:34 ZOMBIE, floor 1 | 1 generator to fix | Noise: ← stairs up | Breaking it"
    (line ~needed:1 ~noise:(By_stairs_up, -1, 0) Zombie barricade);
  is
    "longest"
    "12:34 ZOMBIE, floor 1 | Exits open | Noise: ↘ stairs down | Lunge in 5 s"
    (line ~needed:0 ~countdown:5 ~noise:(By_stairs_down, 1, 1) Zombie []);
  is
    "way out"
    "12:34 HUMAN, floor 1 | Get out | Safe here, out in 4 s"
    (line ~needed:0 ~countdown:4 ~under:Daylight Human [])
;;

(* As they are on the page, out of the lab. *)
let test_people () =
  let picture role ~is_player =
    let pixels = Hashtbl.create 64 in
    Person.iter role ~is_player (fun ~x ~y color ->
      check "inside" (x >= 0 && x < Person.width && y >= 0 && y < Person.height);
      check "once" (not (Hashtbl.mem pixels (x, y)));
      Hashtbl.add pixels (x, y) (Color.to_bits color));
    check "someone" (Hashtbl.length pixels > 20);
    pixels
  in
  let differ a b =
    Hashtbl.fold
      (fun place color n -> if Hashtbl.find_opt b place = Some color then n else n + 1)
      a
      0
  in
  let human = picture Human and zombie = picture Zombie in
  check "zombies look different" (differ (human ~is_player:false) (zombie ~is_player:false) > 8);
  check "the player stands out" (differ (human ~is_player:true) (human ~is_player:false) > 4);
  check "as a zombie too" (differ (zombie ~is_player:true) (zombie ~is_player:false) > 2)
;;

let () =
  let hidden part = (Printf.sprintf "nothing is hidden, %d" part, test_nothing_is_hidden ~part) in
  (* The longest first, so that nothing waits for them at the end. *)
  Parallel.run
    "picture"
    [ hidden 0; hidden 1; hidden 2; hidden 3;
      ("memory", test_memory);
      ("moves", test_moves);
      ("usual_terminal", test_usual_terminal);
      ("lab", test_lab);
      ("heartbeat", test_heartbeat);
      ("lamps", test_lamps);
      ("news", test_news);
      ("gliding", test_gliding);
      ("fading", test_fading);
      ("ways", test_ways);
      ("blocks", test_blocks);
      ("see_through", test_see_through);
      ("in_front_of_stairs", test_in_front_of_stairs);
      ("people", test_people);
      ("scent", test_scent);
      ("glowing_stairs", test_glowing_stairs);
      ("unseen_is_dark", test_unseen_is_dark);
      ("any_size", test_any_size);
      ("crop", test_crop);
      ("light_is_smooth", test_light_is_smooth)
    ]
;;
