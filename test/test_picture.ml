(* What the player sees must be on the screen: nothing the server sends may be hidden
   by what is drawn in front of it. *)

open Zamlbie

let check what ok = if not ok then failwith what
let rng = Random.State.make [| 25 |]
let int bound = Random.State.int rng bound
let tiles = [ View.Floor; Wall; Glass; Stairs_up; Stairs_down; Human; Zombie ]

(* Large enough for any scene. *)
let width = 140
let height = 100

let scene ?(floor = 0) cells =
  let builder = View.Builder.create ~max_cells:(List.length cells) in
  View.Builder.start builder ~floor;
  List.iter (fun ((x, y), tile) -> View.Builder.add builder ~x ~y tile) cells;
  Scene.of_view (View.Builder.finish builder)
;;

let draw scene = Picture.draw scene ~width ~height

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
  for _ = 1 to 400 do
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
  check "all pairs of tiles were compared" (Hashtbl.length least = 21);
  Hashtbl.iter
    (fun _ n -> check (Printf.sprintf "a tile can hardly be seen: %d pixels" n) (n >= 12))
    least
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

let () =
  test_nothing_is_hidden ();
  test_unseen_is_dark ();
  test_any_size ();
  test_usual_terminal ();
  print_endline "picture: all checks passed"
;;
