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
    Barricade { planks = 1 }; Barricade { planks = View.planks }
  ]
;;

(* Large enough for any scene. *)
let width = 140
let height = 100

let view ?(floor = 0) ?moved ?(danger = 0) cells =
  let builder = View.Builder.create ~max_cells:(List.length cells) in
  View.Builder.start builder ~floor;
  View.Builder.set_status builder Playing ~needed:1 ~danger ~seconds_left:9;
  Option.iter (fun (dx, dy) -> View.Builder.set_moved builder ~dx ~dy) moved;
  List.iter (fun ((x, y), tile) -> View.Builder.add builder ~x ~y tile) cells;
  View.Builder.finish builder
;;

let scene ?floor cells = Scene.of_view (view ?floor cells)

let draw scene = Picture.draw scene ~width ~height
let draw_still cells = draw (scene cells)

(* How many pixels anyone would say are different. *)
let differences a b =
  let count = ref 0 in
  for y = 0 to height - 1 do
    for x = 0 to width - 1 do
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
    let picture = draw (scene ~floor cells) in
    let position, tile = List.nth cells (int (List.length cells)) in
    List.iter
      (fun other ->
        if other <> tile
        then (
          let changed =
            List.map (fun (p, t) -> (p, if p = position then other else t)) cells
          in
          let n = differences picture (draw (scene ~floor changed)) in
          let pair = (min tile other, max tile other) in
          let before = Option.value (Hashtbl.find_opt least pair) ~default:max_int in
          Hashtbl.replace least pair (min before n)))
      tiles
  done;
  check "all pairs of tiles were compared" (Hashtbl.length least = 105);
  (* Someone in front of a cell already hides half of its 24 pixels, and a few others look
     alike by chance. *)
  Hashtbl.iter
    (fun _ n -> check (Printf.sprintf "a tile can hardly be seen: %d pixels" n) (n >= 8))
    least
;;

(* Each lamp counts: it tells how the repair goes. *)
let test_lamps () =
  for _ = 1 to 100 do
    let cells = random_cells () in
    let position, _ = List.nth cells (int (List.length cells)) in
    let picture lamps =
      draw_still
        (List.map (fun (p, t) -> (p, if p = position then generator lamps else t)) cells)
    in
    for lamps = 1 to View.lamps do
      check "a lamp can be seen" (differences (picture (lamps - 1)) (picture lamps) >= 1)
    done
  done
;;

(* The heart is felt at the edges, and never hides what is around the player. *)
let test_heartbeat () =
  let cells = List.init 441 (fun i -> (((i mod 21) - 10, (i / 21) - 10), View.Floor)) in
  let draw ?(progress = 0.) danger =
    Picture.draw (Scene.of_view (view ~danger cells)) ~progress ~width:80 ~height:46
  in
  let red picture ~x ~y =
    let color = Picture.pixel picture ~x ~y in
    color.r - Int.max color.g color.b
  in
  for danger = 1 to View.max_danger do
    let weaker = draw (danger - 1)
    and picture = draw danger in
    List.iter
      (fun (x, y) -> check "stronger" (red picture ~x ~y > red weaker ~x ~y + 10))
      [ (0, 0); (79, 45); (0, 23); (40, 0) ];
    check "a beat fades" (red (draw ~progress:1. danger) ~x:0 ~y:0 < red picture ~x:0 ~y:0);
    let middle picture = Picture.pixel picture ~x:40 ~y:23 in
    check "the middle is clear" (middle picture = middle (draw 0))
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
  let nobody_moved = [ ((0, 0), (0, 0)); ((3, 1), (3, 1)) ] in
  let now = [ ((3, 1), View.Human) ] in
  same "too far" (origins ~moved:(0, 0) [ ((3, 3), Human) ] now) nobody_moved;
  same "stairs" (origins ~floor:1 ~moved:(1, 0) [ ((3, 1), Human) ] now) nobody_moved;
  same "missed too much" (origins ~moved:(8, 0) [ ((10, 1), Human) ] now) nobody_moved;
  (* Everyone comes from a cell of their own, a step away at most. *)
  for _ = 1 to 5_000 do
    let some_people () =
      List.init (int 12) (fun _ ->
        ((1 + int 4, int 4), if int 2 = 0 then View.Human else Zombie))
      |> List.sort_uniq (fun (a, _) (b, _) -> compare a b)
    in
    let before = some_people () in
    let traced = origins ~moved:(0, 0) before (some_people ()) in
    let moved = List.filter (fun (now, from) -> now <> from) traced in
    List.iter
      (fun ((x, y), (from_x, from_y)) ->
        check "a step" (abs (x - from_x) + abs (y - from_y) = 1);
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
  check "it arrives" (differences arrived (draw_still cells) = 0)
;;

let () =
  test_moves ();
  test_gliding ();
  test_nothing_is_hidden ();
  test_lamps ();
  test_heartbeat ();
  test_unseen_is_dark ();
  test_any_size ();
  test_usual_terminal ();
  print_endline "picture: all checks passed"
;;
