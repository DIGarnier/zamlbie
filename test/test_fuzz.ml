(* Attacks the binary protocol: whatever the bytes, decoding must not raise, and a
   message that is accepted must be the one and only encoding of what it means. *)

open Zamlbie

let rng = Random.State.make [| 2024 |]
let int bound = Random.State.int rng bound
let accepted = ref 0

let before =
  let rules = Result.get_ok (Rules.validate Config.default_game_config) in
  let practice = Practice.start ~rng rules in
  match Practice.now practice with
  | Update view -> ref (Scene.of_view view)
  | Waiting _ | Game_over _ -> failwith "it starts at once"
;;

let fail what message = failwith (Printf.sprintf "%s: %S" what message)

let decode phase message =
  match Protocol.decode phase message with
  | result -> result
  | exception exn -> fail ("decoding raised " ^ Printexc.to_string exn) message
;;

(* The format of updates, written a second time on purpose: 'U', the floor, the motion, or
   the place and the seed, the stage, what is needed, the danger, the noise, the time, what is under the
   player, their catches, when they will be out, what they smell and their task in 4 bytes, how far
   the staircase to take is, then the cells. *)
let is_update message =
  let length = String.length message in
  let rec tiles_are_known at =
    at >= length || (Char.code message.[at] <= 97 && tiles_are_known (at + 3))
  in
  length >= 22
  && message.[0] = 'U'
  && length mod 3 = 1
  && tiles_are_known 24
  && abs (String.get_int8 message 20) <= 10
  && abs (String.get_int8 message 21) <= 10
  && message.[12] <= '\097'
  && message.[15] <= '\018'
  && Option.is_some
       (Repair.decode_task (Int32.to_int (String.get_int32_be message 16) land 0xffffffff))
  && message.[6] <= '\001'
  && message.[8] <= '\003'
  && Char.code message.[9] <= 27
  && not (List.mem (Char.code message.[9]) [ 5; 14; 23 ])
  && (message.[2] <> '\x80' || Char.code message.[3] < 120)
;;

let picture = Picture.create ()

let attack (type p) (phase : p Protocol.phase) message =
  match decode phase message with
  | Error _ -> ()
  | Ok event ->
    incr accepted;
    if Protocol.encode event <> message then fail "accepted a second spelling" message;
    (match event with
     | Update view ->
       (* What the client does with it. *)
       let cells = ref 0 in
       View.iter view ~f:(fun ~x ~y _ ->
         if abs x > 128 || abs y > 128 then fail "impossible position" message;
         incr cells);
       if String.length message <> 22 + (3 * !cells) then fail "cells were lost" message;
       if int 100 = 0
       then (
         let scene = Scene.of_view ~before:!before view in
         before := scene;
         Picture.draw picture scene ~progress:0.4 ~columns:80 ~height:46)
     | Joined _ | Rejected _ | Waiting _ | Game_over _ -> ())
;;

let attack_all message =
  attack Joining message;
  attack Playing message;
  (match decode Playing message with
   | Ok (Update _) -> if not (is_update message) then fail "accepted a bad update" message
   | Ok (Waiting _ | Game_over _) | Error _ ->
     if is_update message then fail "refused a good update" message);
  match Protocol.decode_command message with
  | None -> ()
  | Some command ->
    if Protocol.encode_command command <> message then fail "command" message
;;

let every_short_message () =
  attack_all "";
  for a = 0 to 255 do
    attack_all (String.make 1 (Char.chr a));
    for b = 0 to 255 do
      attack_all (Printf.sprintf "%c%c" (Char.chr a) (Char.chr b))
    done
  done
;;

let random_string length = String.init length (fun _ -> Char.chr (int 256))

let random_view () =
  let count = int 100 in
  let builder = View.Builder.create ~max_cells:(count + 1) in
  let tiles =
    [| View.Floor; Wall; Glass; Stairs_up; Stairs_down; Human; Zombie; Exit_closed; Exit_open;
       Daylight; Generator { lamps = Option.get (Sides.of_int (int 81)) }; Shelf; Barricade { planks = 1 + int 3 };
       Tracks { freshness = 1 + int 3 }
    |]
  in
  let cells =
    List.init count (fun _ -> (int 21 - 10, int 21 - 10, tiles.(int 14)))
  in
  let floor = int 50 in
  View.Builder.start builder ~floor;
  let motion =
    if int 4 = 0
    then (
      let seed = int 65_536 in
      let place = int 120 in
      View.Builder.set_elsewhere builder ~seed ~place;
      View.Elsewhere { seed; place })
    else (
      let dx = int 65_280 - 32_512
      and dy = int 7 - 3 in
      View.Builder.set_moved builder ~dx ~dy;
      Moved { dx; dy })
  in
  let stage = [| View.Playing; Watching |].(int 2)
  and needed = int 256
  and danger = int 4
  and seconds_left = int 65_536
  and catches = int 256
  and countdown = int 256
  and under = tiles.(int 14) in
  View.Builder.set_status builder stage ~needed ~danger ~seconds_left ~catches ~countdown;
  View.Builder.add builder ~x:0 ~y:0 under;
  View.Builder.take_as_under builder;
  let noise =
    let way = [| View.Straight; By_stairs_up; By_stairs_down |].(int 3) in
    match (int 3 - 1, int 3 - 1) with
    | 0, 0 -> None
    | dx, dy ->
      View.Builder.set_noise builder way ~dx ~dy;
      Some (way, dx, dy)
  in
  let scent =
    let arcs =
      [| (View.Left, -5, 1); (Right, 5, -1); (Up_left, -3, -4); (Up_right, 0, -2);
         (Down_left, -1, 7); (Down_right, 2, 3)
      |]
    in
    if int 3 = 0
    then None
    else (
      let way = [| View.Straight; By_stairs_up; By_stairs_down |].(int 3)
      and arc, dx, dy = arcs.(int 6) in
      View.Builder.set_scent builder way ~dx ~dy;
      Some (way, arc))
  in
  let stairs =
    match (int 21 - 10, int 21 - 10) with
    | _ when int 2 = 0 -> None
    | 0, 0 -> None
    | x, y ->
      View.Builder.set_stairs builder ~x ~y;
      Some (x, y)
  in
  let task : View.task =
    match int 3 with
    | 0 -> No_task
    | 1 -> Breaker [| Repair.Idle; Mine (1 + int 100); Theirs (1 + int 100) |].(int 3)
    | _ -> Panel (Panel.make rng `Wires)
  in
  View.Builder.set_task builder (Repair.encode_task task);
  List.iter (fun (x, y, tile) -> View.Builder.add builder ~x ~y tile) cells;
  let view = View.Builder.finish builder in
  let read = ref [] in
  View.iter view ~f:(fun ~x ~y tile -> read := (x, y, tile) :: !read);
  if List.rev !read <> cells || View.floor view <> floor || View.motion view <> motion
     || View.status view <> { stage; needed; danger; noise; scent; stairs; seconds_left; under; catches; countdown; task }
  then failwith "view changed";
  view
;;

let random_message () =
  let count () = int 65_536 in
  let waiting () : Waiting.t =
    { here = count ();
      seats = count ();
      ready = count ();
      is_ready = int 2 = 0;
      starts_in = (if int 2 = 0 then None else Some (int 65_535))
    }
  in
  match int 7 with
  | 0 -> Protocol.encode (Joined (int 1_000_000))
  | 1 -> Protocol.encode (Rejected (random_string (int 20)))
  | 2 ->
    let fate = [| Game.Escaped; Infected; Left_behind; First_zombie |].(int 4) in
    Protocol.encode
      (Game_over
         { result =
             { fate;
               escaped = count ();
               infected = count ();
               left_behind = count ();
               catches = count ()
             };
           round = count ();
           points = count ();
           best = count ();
           next = waiting ()
         })
  | 3 -> Protocol.encode (Waiting (waiting ()))
  | _ -> Protocol.encode (Update (random_view ()))
;;

(* What a bug or an attacker could do to a valid message. *)
let damage message =
  let length = String.length message in
  let at = int length in
  let before = String.sub message 0 at
  and after = String.sub message at (length - at) in
  match int 5 with
  | 0 -> before
  | 1 -> after
  | 2 -> before ^ random_string (1 + int 4) ^ after
  | 3 -> message ^ message
  | _ ->
    String.mapi
      (fun i c -> if i = at then Char.chr (Char.code c lxor (1 lsl int 8)) else c)
      message
;;

let too_far_is_refused () =
  List.iter
    (fun (x, y) ->
      let builder = View.Builder.create ~max_cells:1 in
      View.Builder.start builder ~floor:0;
      match View.Builder.add builder ~x ~y Floor with
      | () -> failwith "a position that doesn't fit was accepted"
      | exception Invalid_argument _ -> ())
    [ (11, 0); (0, 11); (-11, 0); (0, -11); (max_int, 0); (min_int, 0) ]
;;

let () =
  too_far_is_refused ();
  every_short_message ();
  List.iter
    attack_all
    [ "J0x10"; "J1_000"; "J+1"; "J-1"; "J01"; "J 1"; "J99999999999999999999"; "J0b1"; "J0u1" ];
  for _ = 1 to 100_000 do
    let message = random_message () in
    let before = !accepted in
    attack_all message;
    if !accepted = before then fail "refused a valid message" message;
    let damaged = damage message in
    attack_all damaged;
    if damaged <> "" then attack_all (damage damaged);
    attack_all ((if int 2 = 0 then "J" else "U") ^ random_string (int 30))
  done;
  Printf.printf "fuzz: all checks passed (%d messages accepted)\n" !accepted
;;
