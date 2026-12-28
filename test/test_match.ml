(* Whole matches, on a clock that doesn't wait. The players only know what is sent to them,
   as anyone who looks at the screen: what the server says must be enough to win. *)

open Zamlbie

let is_first view =
  match View.motion view with
  | Elsewhere _ -> true
  | Moved _ -> false
;;

let check what ok = if not ok then failwith ("check failed: " ^ what)

let config : Game_t.config =
  { Config.default_game_config with
    max_player_count = 5;
    map = `Open;
    window_probability = 0.;
    number_of_floor = 2
  }
;;

let steps : (Game.move * (int * int)) list =
  [ (`Up, (0, -1)); (`Down, (0, 1)); (`Left, (-1, 0)); (`Right, (1, 0)) ]
;;

(* Goes where the hint says, around what is in the way. *)
let choose_move view : Game.move option =
  let around = Hashtbl.create 200 in
  View.iter view ~f:(fun ~x ~y tile -> Hashtbl.replace around (x, y) tile);
  let next_to wanted =
    List.find_opt
      (fun (_, place) -> Option.fold (Hashtbl.find_opt around place) ~none:false ~some:wanted)
      steps
  in
  let is_broken = function
    | View.Generator { lamps } -> not (Sides.works lamps)
    | _ -> false
  in
  let is_way_out tile = tile = View.Exit_open in
  match (next_to is_way_out, next_to is_broken, (View.status view).hint) with
  | Some (move, _), _, _ -> Some move
  | None, Some _, _ -> None
  | None, None, None -> None
  | None, None, Some (way, dx, dy) ->
    let is_free (_, place) =
      match Hashtbl.find_opt around place with
      | Some (Floor | Route _ | Daylight | Human | Shelf | Barricade _) -> true
      | Some Stairs_up -> way = By_stairs_up
      | Some Stairs_down -> way = By_stairs_down
      | _ -> false
    in
    let free = List.filter is_free steps in
    let good = List.filter (fun (_, (x, y)) -> (x * dx) + (y * dy) > 0) free in
    let choices = if good = [] || Random.int 6 = 0 then free else good in
    if choices = []
    then None
    else Some (fst (List.nth choices (Random.int (List.length choices))))
;;

type report =
  { standing : Standing.t;
    last_view : View.t;
    watched : int;
    (* Whether they were seen in the light of an open exit. *)
    was_lit : bool
  }

let cells view =
  let cells = ref [] in
  View.iter view ~f:(fun ~x ~y tile -> cells := (x, y, tile) :: !cells);
  !cells
;;

let role view =
  match List.find (fun (x, y, _) -> (x, y) = (0, 0)) (cells view) with
  | _, _, View.Zombie -> Game.Zombie
  | _ -> Human
;;

(* How a player spends the time after a game. *)
type rest =
  | Again
  | Sleep
  | Leave

(* Plays until they are sent away or leave, and reports on every game. Some won't leave the
   building, for the others to have someone to watch. *)
let take_part ~stays ~rest game_match seat =
  let was_lit = ref false in
  let rec watch reports (last : View.t option) ~watched =
    match Match.Seat.next_screen seat with
    | Aborted -> (`Sent_away, List.rev reports)
    | Game_over standing ->
      check "not ready yet" (not standing.is_ready);
      let last_view = Option.get last in
      let reports = { standing; last_view; watched; was_lit = !was_lit } :: reports in
      (match rest standing with
       | Leave -> (`Left, List.rev reports)
       | Again ->
         Match.play_again game_match seat;
         wait reports ~is_ready:true
       | Sleep -> wait reports ~is_ready:false)
    | View view ->
      let stage view = (View.status view).stage in
      if stage view = Playing && (View.status view).under = Daylight then was_lit := true;
      (match (Option.map stage last, stage view) with
       (* The last to join may not have had to wait. *)
       | None, (Waiting | Playing) | Some Waiting, Waiting | Some Playing, Playing -> ()
       | Some Watching, Watching -> ()
       | Some Waiting, Playing | Some Playing, Watching ->
         check "it starts anew" (is_first view)
       | _ -> failwith "stages out of order");
      if stage view = Playing && role view = Human && not stays
      then (
        (match Repairer.next view with
         | Some (Go move) when role view = Game.Human -> Match.Seat.move seat move
         | Some Pull -> Match.Seat.act seat
         | Some Stay -> ()
         | Some (Put panel) -> Match.Seat.put seat panel
         | Some (Go _) | None ->
           if Random.int 10 = 0 then Match.Seat.act seat;
           Option.iter (Match.Seat.move seat) (choose_move view)))
      else if stage view = Playing && role view = Human
      then (
        let is_still =
          match View.motion view with
          | Elsewhere _ | Moved { dx = 0; dy = 0 } -> true
          | Moved _ -> false
        in
        check "nobody moves them" is_still)
      else if stage view = Playing
      then
        (* Zombies are lazy, and wait for humans to come. *)
        List.iter
          (fun (move, (dx, dy)) ->
            if List.mem (dx, dy, View.Human) (cells view) then Match.Seat.move seat move)
          steps;
      watch reports (Some view) ~watched:(if stage view = Watching then watched + 1 else watched)
  and wait reports ~is_ready =
    match Match.Seat.next_screen seat with
    | Aborted -> (`Sent_away, List.rev reports)
    | Game_over standing ->
      check "counted" (standing.is_ready = is_ready && standing.ready <= standing.here);
      check "waits for them" (is_ready || standing.ready < standing.here);
      check "the same game" (standing.round = (List.hd reports).standing.round);
      (* They are impatient. *)
      Match.Seat.move seat `Up;
      wait reports ~is_ready
    | View view ->
      check "a new game" (is_ready && is_first view);
      was_lit := false;
      check "from the start" ((View.status view).stage = Playing);
      watch reports (Some view) ~watched:0
  in
  watch [] None ~watched:0
;;

(* Five play. The last falls asleep after the first game, and the next leaves after the
   second, when someone else comes. *)
let play_match clock =
  let rules = Result.get_ok (Rules.validate config) in
  let statuses = ref [] in
  let notify status = statuses := status :: !statuses in
  let game_match = Match.create ~clock ~canvas:(Game.canvas ()) ~notify rules in
  let ends = Array.make 6 None in
  let second_is_over, tell = Eio.Promise.create () in
  let join i ~rest () =
    match Match.with_seat game_match (take_part ~stays:(i < 2) ~rest game_match) with
    | Ok ended -> ends.(i) <- Some ended
    | Error _ -> failwith "could not join"
  in
  (* The first two want to play again after 3 and 6 seconds. *)
  let play_three i (standing : Standing.t) =
    if standing.round = 1 then Eio.Time.Mono.sleep clock (float (3 * (i + 1)));
    if standing.round < 3 then Again else Leave
  in
  let start = Eio.Time.Mono.now clock in
  let slept_for = ref 0. in
  let seconds () =
    Mtime.Span.to_float_ns (Mtime.span start (Eio.Time.Mono.now clock)) /. 1e9
  in
  Eio.Fiber.all
    [ (fun () -> Match.run ~clock ~on_tick:(fun ~late:_ -> ()) game_match);
      join 0 ~rest:(play_three 0);
      join 1 ~rest:(play_three 1);
      join 2 ~rest:(play_three 2);
      join 3 ~rest:(fun { round; _ } ->
        if round = 1
        then (
          Eio.Time.Mono.sleep clock 12.;
          Again)
        else (
          (* The others wait for someone who thinks about it. *)
          Eio.Time.Mono.sleep clock 1.;
          Eio.Promise.resolve tell ();
          Eio.Time.Mono.sleep clock 1.;
          Leave));
      (fun () ->
        let fell_asleep = ref 0. in
        join
          4
          ~rest:(fun _ ->
            fell_asleep := seconds ();
            Sleep)
          ();
        slept_for := seconds () -. !fell_asleep);
      (fun () ->
        Eio.Promise.await second_is_over;
        join 5 ~rest:(play_three 5) ())
    ];
  check
    (Printf.sprintf "not for ever: %g" !slept_for)
    (!slept_for > 25.9 && !slept_for < 26.1);
  let started = List.length (List.filter (( = ) Match.Started) !statuses) in
  check "three games" (started = 3 && List.hd !statuses = Ended);
  check "it is over" (Match.with_seat game_match (fun _ -> ()) = Error Finished);
  let ends = Array.to_list ends |> List.map Option.get in
  check
    "how it ended for them"
    (List.map fst ends = [ `Left; `Left; `Left; `Left; `Sent_away; `Left ]);
  let reports = List.map snd ends in
  check "games played" (List.map List.length reports = [ 3; 3; 3; 2; 1; 1 ]);
  reports
;;

(* An hour can go by without anyone playing, but not here. *)
let check_boredom clock =
  let rules = Result.get_ok (Rules.validate { config with max_player_count = 2 }) in
  let game_match = Match.create ~clock ~canvas:(Game.canvas ()) ~notify:ignore rules in
  let start = Eio.Time.Mono.now clock in
  let ends = ref [] in
  let join () =
    let ended =
      Match.with_seat game_match (take_part ~stays:true ~rest:(fun _ -> Sleep) game_match)
    in
    ends := Result.get_ok ended :: !ends
  in
  Eio.Fiber.all
    [ (fun () -> Match.run ~clock ~on_tick:(fun ~late:_ -> ()) game_match); join; join ];
  let span = Mtime.span start (Eio.Time.Mono.now clock) in
  let seconds = Mtime.Span.to_float_ns span /. 1e9 in
  check "five minutes" (Float.abs (seconds -. float config.time_limit -. 300.) < 1.);
  check "both" (List.map fst !ends = [ `Sent_away; `Sent_away ])
;;

(* The clock writes a line there each time it goes on. *)
let without_stderr f =
  flush stderr;
  let stderr' = Unix.dup Unix.stderr in
  let nowhere = Unix.openfile "/dev/null" [ O_WRONLY ] 0 in
  Unix.dup2 nowhere Unix.stderr;
  Unix.close nowhere;
  Fun.protect f ~finally:(fun () ->
    flush stderr;
    Unix.dup2 stderr' Unix.stderr;
    Unix.close stderr')
;;

let () =
  let escaped = ref 0
  and played = ref 0
  and watched = ref 0
  and scored = ref 0 in
  without_stderr (fun () ->
    Eio_mock.Backend.run_full (fun env ->
      check_boredom env#mono_clock;
      for _ = 1 to 12 do
        let players = play_match env#mono_clock in
        let firsts = ref [] in
        for round = 1 to 3 do
          let of_round r = r.standing.round = round in
          let reports = List.map (List.find_opt of_round) players in
          let first_two = List.filteri (fun i _ -> i < 2) reports |> List.map Option.get in
          let there = List.filter_map Fun.id reports in
          let fate r = r.standing.result.fate in
          let count f = List.length (List.filter (fun r -> fate r = f) there) in
          List.iteri
            (fun i r ->
              if Option.map fate r = Some First_zombie then firsts := i :: !firsts)
            reports;
          let sum f = List.fold_left (fun n r -> n + f r) 0 there in
          let best = List.fold_left (fun n r -> Int.max n r.standing.points) 0 there in
          List.iter
            (fun { standing = { result; best = best'; here; _ }; _ } ->
              check
                "counts"
                (count First_zombie = 1
                 && result.escaped = count Escaped
                 && result.infected = count Infected
                 && result.left_behind = count Left_behind);
              check "best" (best' = best || round = 3);
              check "here" (here = List.length there || round = 3))
            there;
          let catches = sum (fun r -> r.standing.result.catches) in
          check "all were caught by someone" (catches >= count Infected);
          check
            "who stays doesn't escape"
            (List.for_all (fun r -> fate r <> Escaped || r.was_lit) first_two);
          (* All who watch see what one who is inside sees. *)
          let inside = List.filter (fun r -> fate r = Left_behind) there in
          List.iter
            (fun r ->
              if fate r = Escaped
              then (
                incr escaped;
                watched := !watched + r.watched;
                check
                  "watches someone inside"
                  (inside = []
                   || List.exists (fun i -> cells i.last_view = cells r.last_view) inside))
              else check "nothing to watch" (r.watched = 0);
              if fate r <> First_zombie then incr played)
            (List.filteri (fun i _ -> i >= 2) there)
        done;
        check "everyone gets their turn" (List.length (List.sort_uniq compare !firsts) = 3);
        List.iter
          (fun reports ->
            let points =
              List.fold_left
                (fun points { standing; _ } ->
                  let points = points + Game.points standing.result in
                  check "points add up" (standing.points = points);
                  points)
                0
                reports
            in
            scored := !scored + points)
          players
      done));
  check (Printf.sprintf "%d points" !scored) (!scored > 30);
  check
    (Printf.sprintf "%d of %d escaped, %d views" !escaped !played !watched)
    (2 * !escaped > !played && !watched > 1000);
  print_endline "match: all checks passed"
;;
