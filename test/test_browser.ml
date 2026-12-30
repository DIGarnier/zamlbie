(* What the client for browsers is made of, except for what only runs there. *)

let check what ok = if not ok then failwith what

(* As much as a browser shows. *)
let around_columns = (Sheet.columns / 2) - 1
let around_rows = (Sheet.rows / 2) - 1

let known_of scene =
  let known = Cells.create ~outside:None in
  Cells.fill
    known
    ~left:(-around_columns - 2)
    ~right:(around_columns + 2)
    ~top:(-around_rows - 2)
    ~bottom:(around_rows + 2)
    (fun ~x ~y -> Scene.remembered scene ~x ~y);
  known
;;

let paint sheet scene known ~patience ~f =
  Sheet.update
    sheet
    scene
    known
    ~left:(-around_columns)
    ~right:around_columns
    ~top:(-around_rows)
    ~bottom:around_rows
    ~patience
    ~f
;;

(* All the bytes of a slot. *)
let slot sheet ~column ~row =
  let part bytes size =
    List.init Sheet.slot_height (fun y ->
      let start = ((((row * Sheet.slot_height) + y) * Sheet.width) + (column * Sheet.slot_width)) * size in
      String.init (Sheet.slot_width * size) (fun i -> Char.chr bytes.{start + i}))
  in
  String.concat "" (part (Sheet.colors sheet) 4 @ part (Sheet.finishes sheet) 2)
;;

let every_known scene known f =
  for y = -around_rows to around_rows do
    for x = -around_columns to around_columns do
      if Option.is_some (Cells.get known ~x ~y)
      then (
        let #(at_x, at_y) = Scene.place scene ~x ~y in
        f ~column:(Sheet.column_of_place at_x) ~row:(Sheet.row_of_place at_y))
    done
  done
;;

(* A sheet that follows a player looks like a new one, and few cells are painted for it. *)
let test_sheet () =
  let sheet = Sheet.create ()
  and views = ref 0
  and painted = ref 0
  and old = Hashtbl.create 1000 in
  Walk.walk ~seed:3 ~views:200 (fun scene ~is_next ->
    let known = known_of scene
    and changed = Hashtbl.create 100 in
    let is_done =
      paint sheet scene known ~patience:max_int ~f:(fun ~column ~row ->
        Hashtbl.replace changed (column, row) ())
    in
    check "a patient sheet is always up to date" is_done;
    if is_next
    then (
      incr views;
      painted := !painted + Hashtbl.length changed);
    every_known scene known (fun ~column ~row ->
      let now = slot sheet ~column ~row in
      if Hashtbl.find_opt old (column, row) <> Some now
      then check "what changes is told" (Hashtbl.mem changed (column, row));
      Hashtbl.replace old (column, row) now);
    if !views mod 10 = 0
    then (
      let other = Sheet.create () in
      let (_ : bool) = paint other scene known ~patience:0 ~f:(fun ~column:_ ~row:_ -> ()) in
      every_known scene known (fun ~column ~row ->
        check
          "a cell is the same however the player came there"
          (slot sheet ~column ~row = slot other ~column ~row))));
  let average = !painted / !views in
  check (Printf.sprintf "few cells are painted: %d" average) (average > 0 && average < 60)
;;

(* Stains can wait, but not for ever. *)
let test_patience () =
  let sheet = Sheet.create ()
  and most = ref 0
  and is_done = ref true in
  Walk.walk ~seed:5 ~views:100 (fun scene ~is_next:_ ->
    let known = known_of scene in
    let (_ : bool) = paint sheet scene known ~patience:0 ~f:(fun ~column:_ ~row:_ -> ()) in
    for _ = 1 to 30 do
      let count = ref 0 in
      is_done
      := paint sheet scene known ~patience:7 ~f:(fun ~column:_ ~row:_ -> incr count);
      most := Int.max !most !count
    done);
  check "no more than asked are painted at once" (!most = 7);
  check "all are painted in the end" !is_done
;;

let test_people_and_tracks () =
  let sheet = Sheet.create () in
  let looks =
    List.map
      (fun column -> slot sheet ~column ~row:Sheet.rows)
      ([ Sheet.person Human ~is_blind:false ~is_player:false;
         Sheet.person Human ~is_blind:false ~is_player:true;
         Sheet.person Zombie ~is_blind:false ~is_player:false;
         Sheet.person Zombie ~is_blind:false ~is_player:true;
         Sheet.person Zombie ~is_blind:true ~is_player:false;
         Sheet.person Zombie ~is_blind:true ~is_player:true;
         Sheet.fuse_light;
         Sheet.flare_light
       ]
       @ List.init View.freshest (fun i -> Sheet.tracks ~freshness:(i + 1)))
  in
  let empty = slot sheet ~column:(Sheet.columns - 1) ~row:Sheet.rows in
  check "all are there" (not (List.mem empty looks));
  check
    "all are different"
    (List.length (List.sort_uniq String.compare looks) = List.length looks)
;;

(* A view of someone alone in a large room, who has just moved. *)
let scene ?before ?(others = []) ~dx ~dy () =
  let builder = View.Builder.create () in
  View.Builder.start builder ~floor:0;
  if Option.is_some before
  then View.Builder.set_moved builder ~dx ~dy
  else View.Builder.set_elsewhere builder ~seed:1 ~place:0;
  View.Builder.set_status
    builder
    Playing
    ~needed:2
    ~danger:0
    ~seconds_left:100
    ~catches:0
    ~countdown:0;
  View.Builder.add builder ~x:0 ~y:0 Floor;
  for y = -5 to 5 do
    for x = -5 to 5 do
      View.Builder.add builder ~x ~y Floor
    done
  done;
  View.Builder.add builder ~x:0 ~y:0 Human;
  List.iter (fun (x, y) -> View.Builder.add builder ~x ~y Zombie) others;
  Scene.of_view ?before (View.Builder.finish builder)
;;

(* Walks for a while then stops, with views that come early and late by [jitter]. Returns
   where the player is on the screen for each frame, in cells from the start. *)
let glide ~jitter ~steps ~stops =
  let tick = 0.5
  and frame = 1. /. 120.
  and rng = Random.State.make [| 9 |] in
  let pace = Pace.create ~tick in
  let places = ref [] in
  let first = scene ~dx:0 ~dy:0 () in
  let start = Motion.next first ~now:0. ~duration:(Pace.next_view pace ~now:0.) in
  let time = ref 0. in
  let rec go i before motion ~at =
    let arrives =
      (tick *. float i) +. (jitter *. tick *. (Random.State.float rng 2. -. 1.))
    in
    while !time < arrives do
      let #(x, _) = Motion.player motion ~now:!time in
      places := (float at +. x) :: !places;
      time := !time +. frame
    done;
    if i < steps + stops
    then (
      let dx = if i <= steps then 1 else 0 in
      let scene = scene ~before ~dx ~dy:0 () in
      let duration = Pace.next_view pace ~now:arrives in
      let motion = Motion.next ~before:motion scene ~now:arrives ~duration in
      go (i + 1) scene motion ~at:(at + dx))
  in
  go 1 first start ~at:0;
  List.rev !places
;;

let test_motion () =
  let speeds places =
    let rec go = function
      | a :: (b :: _ as others) -> ((b -. a) *. 120.) :: go others
      | [ _ ] | [] -> []
    in
    go places
  in
  List.iter
    (fun jitter ->
      let what = Printf.sprintf " with a jitter of %g" jitter in
      let steps = 60 in
      let speeds = speeds (glide ~jitter ~steps ~stops:4) in
      (* It takes a few seconds to know how regular they are. *)
      let moving = List.filteri (fun i _ -> i > 120 * 8 && i < 60 * steps) speeds in
      let is_stopped speed = speed < 0.5 in
      let stopped = List.length (List.filter is_stopped moving)
      and most = List.fold_left Float.max 0. moving in
      (* Now and then a view is later than all those before. *)
      check
        (Printf.sprintf "never stops%s: %d frames of %d" what stopped (List.length moving))
        (stopped = 0 || (jitter > 0.05 && 200 * stopped < List.length moving));
      check (Printf.sprintf "never jumps%s: %g" what most) (most < 2.1 +. (4. *. jitter));
      check
        ("arrives" ^ what)
        (Float.abs (List.fold_left ( +. ) 0. speeds -. (float steps *. 120.)) < 0.01);
      (* Without slowing down at the end, but for the frame in which they stop. *)
      let slow = List.filter (fun speed -> speed > 0.01 && speed < 1.) speeds in
      check ("does not creep" ^ what) (List.length slow <= 6))
    [ 0.; 0.05; 0.1; 0.2 ]
;;

(* Others are the same people from one view to the next, wherever the player goes. *)
let test_others () =
  let first = scene ~others:[ (3, 0); (-3, 2) ] ~dx:0 ~dy:0 () in
  let start = Motion.next first ~now:0. ~duration:1. in
  let after = scene ~before:first ~others:[ (2, 1); (-4, 2); (5, 5) ] ~dx:1 ~dy:0 () in
  let next = Motion.next ~before:start after ~now:10. ~duration:1. in
  let find motion x y =
    List.find
      (fun ({ character; _ } : Motion.person) -> character.x = x && character.y = y)
      (Motion.people motion)
  in
  let same (x, y) (x', y') = (find start x y).slot = (find next x' y').slot in
  check "the player" (same (0, 0) (0, 0));
  check "who walks" (same (3, 0) (2, 1));
  check "who stays" (same (-3, 2) (-4, 2));
  check "who appears" (find next 5 5).is_new;
  let #(x, y) = Motion.offset next (find next 2 1) ~now:10. in
  check "starts from where they were" (x = 0. && y = -1.);
  let #(x, y) = Motion.offset next (find next (-4) 2) ~now:10. in
  check "does not move" (x = 0. && y = 0.);
  let #(x, y) = Motion.offset next (find next 5 5) ~now:10. in
  check "does not come from anywhere" (x = 0. && y = 0.)
;;

(* The bytes for the graphics card say the same as what terminals use. *)
let test_light () =
  let lighting = Lighting.create ()
  and side = Lighting.side in
  let bytes = Bigarray.(Array1.create int8_unsigned c_layout (4 * side * side)) in
  let time = ref 0. in
  Walk.walk ~seed:8 ~views:20 (fun scene ~is_next:_ ->
    time := !time +. 0.37;
    Lighting.update lighting scene ~time:!time ~player:#(0.3, 0.);
    Lighting.write lighting bytes;
    for y = -10 to 10 do
      for x = -10 to 10 do
        let point at = (at + Lighting.around) * Lighting.points in
        let i = 4 * ((point y * side) + point x) in
        let written = float bytes.{i} /. 255. *. Lighting.brightest
        and right =
          Unboxed.to_float
            (Lighting.brightness
               lighting
               ~x:((x * Cells.width) + (Cells.width / 2))
               ~y:((y * Cells.height) + (Cells.height / 2)))
        in
        (* Half a pixel away. *)
        check
          (Printf.sprintf "the light is %g and not %g" written right)
          (Float.abs (written -. right) < 0.12)
      done
    done)
;;

let test_practice () =
  let rules =
    Result.get_ok (Rules.validate { Rules.default_config with time_limit = 5 })
  in
  let practice = Practice.start ~rng:(Random.State.make [| 1 |]) rules in
  let rec play ticks =
    match Practice.now practice with
    | Update _ ->
      Practice.obey practice Ready;
      Practice.tick practice;
      play (ticks + 1)
    | Waiting _ -> failwith "nobody to wait for"
    | Game_over standing -> (ticks, standing)
  in
  let ticks, standing = play 0 in
  check "it lasts as long as it should" (ticks = 10);
  check "the first game" (standing.round = 1 && standing.next.here = 0);
  check "left behind" (standing.result.fate = Left_behind);
  Practice.tick practice;
  Practice.obey practice (Move `Up);
  check "it waits" (Practice.now practice = Game_over standing);
  Practice.obey practice Ready;
  (match Practice.now practice with
   | Update view ->
     check "starts again" ((View.status view).seconds_left = 5);
     check
       "somewhere else"
       (match View.motion view with
        | Elsewhere _ -> true
        | Moved _ -> false)
   | Waiting _ | Game_over _ -> failwith "does not start again");
  let _, standing = play 0 in
  check "the second game" (standing.round = 2)
;;

let () =
  test_sheet ();
  test_patience ();
  test_people_and_tracks ();
  test_motion ();
  test_others ();
  test_light ();
  test_practice ();
  print_endline "browser: all checks passed"
;;
