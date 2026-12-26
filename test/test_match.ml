(* Whole matches, on a clock that doesn't wait. The players only know what is sent to them,
   as anyone who looks at the screen: what the server says must be enough to win. *)

open Zamlbie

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
    | View.Generator { lamps } -> lamps < View.lamps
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
      | Some (Floor | Daylight | Human) -> true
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
  { result : Game.result;
    last_view : View.t;
    watched : int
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

(* One of them won't leave, for the others to have someone to watch. *)
let take_part ~stays seat =
  let rec watch (last : View.t option) ~watched =
    match Match.Seat.next_screen seat with
    | Aborted -> failwith "aborted"
    | Game_over result -> { result; last_view = Option.get last; watched }
    | View view ->
      let stage view = (View.status view).stage in
      (match (Option.map stage last, stage view) with
       (* The last to join may not have had to wait. *)
       | None, (Waiting | Playing) | Some Waiting, Waiting | Some Playing, Playing -> ()
       | Some Watching, Watching -> ()
       | Some Waiting, Playing | Some Playing, Watching ->
         check "it starts anew" (View.motion view = Elsewhere)
       | _ -> failwith "stages out of order");
      if stage view = Playing && role view = Human && not stays
      then Option.iter (Match.Seat.move seat) (choose_move view);
      watch (Some view) ~watched:(if stage view = Watching then watched + 1 else watched)
  in
  watch None ~watched:0
;;

let play_match clock =
  let rules = Result.get_ok (Rules.validate config) in
  let game_match = Match.create ~clock ~canvas:(Game.canvas ()) ~notify:ignore rules in
  let reports = Array.make config.max_player_count None in
  let join i () =
    match Match.with_seat game_match (take_part ~stays:(i < 2)) with
    | Ok report -> reports.(i) <- Some report
    | Error _ -> failwith "could not join"
  in
  Eio.Fiber.all
    ((fun () -> Match.run ~clock ~on_tick:(fun ~late:_ -> ()) game_match)
     :: List.init config.max_player_count join);
  Array.to_list reports |> List.map Option.get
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
  and watched = ref 0 in
  without_stderr (fun () ->
    Eio_mock.Backend.run_full (fun env ->
      for _ = 1 to 30 do
        let reports = play_match env#mono_clock in
        let count fate =
          List.length (List.filter (fun r -> r.result.Game.fate = fate) reports)
        in
        List.iter
          (fun { result; _ } ->
            check
              "counts"
              (count First_zombie = 1
               && result.escaped = count Escaped
               && result.infected = count Infected
               && result.left_behind = count Left_behind))
          reports;
        let first_two = List.filteri (fun i _ -> i < 2) reports in
        check
          "who stays is left behind"
          (List.for_all
             (fun { result = { fate; _ }; _ } -> fate <> Escaped)
             first_two);
        (* All who watch see what one who is inside sees. *)
        let inside = List.filter (fun r -> r.result.fate = Left_behind) reports in
        List.iter
          (fun r ->
            if r.result.fate = Escaped
            then (
              incr escaped;
              watched := !watched + r.watched;
              check
                "watches someone inside"
                (List.exists (fun i -> cells i.last_view = cells r.last_view) inside))
            else check "nothing to watch" (r.watched = 0);
            if r.result.fate <> First_zombie then incr played)
          (List.filteri (fun i _ -> i >= 2) reports)
      done));
  check
    (Printf.sprintf "%d of %d escaped, %d views" !escaped !played !watched)
    (10 * !escaped > 7 * !played && !watched > 1000);
  print_endline "match: all checks passed"
;;
