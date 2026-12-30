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

(* The format of updates, written a second time on purpose, as plainly as possible: a text of
   zeros and ones, from what a view says. *)
let update_of_view view =
  let bits count value =
    String.init count (fun i -> if (value lsr (count - 1 - i)) land 1 = 1 then '1' else '0')
  in
  let rec length value = if value = 0 then 0 else 1 + length (value / 2) in
  let number value =
    let length = length (value + 1) in
    String.make (length - 1) '0' ^ bits length (value + 1)
  in
  let place x y = bits 9 (((y + 10) * 21) + x + 10) in
  let motion =
    match View.motion view with
    | Moved { dx = 0; dy = 0 } -> number 0
    | Moved { dx = -1; dy = 0 } -> number 1 ^ "10"
    | Moved { dx = 1; dy = 0 } -> number 1 ^ "11"
    | Moved { dx = 0; dy = -1 } -> number 1 ^ "00"
    | Moved { dx = 0; dy = 1 } -> number 1 ^ "01"
    | Moved { dx; dy } -> number 2 ^ bits 16 (dx + 32768) ^ bits 16 (dy + 32768)
    | Elsewhere { place; seed } -> number 3 ^ bits 7 place ^ bits 16 seed
  in
  let status = View.status view in
  let way : View.way -> int = function
    | Straight -> 0
    | By_stairs_up -> 1
    | By_stairs_down -> 2
  in
  let noise =
    match status.noise with
    | None -> 0
    | Some (by, dx, dy) -> (9 * way by) + (3 * dy) + dx + 5
  in
  let scent =
    match status.scent with
    | None -> 0
    | Some (by, arc) ->
      let arc =
        match arc with
        | Left -> 1
        | Right -> 2
        | Up_left -> 3
        | Up_right -> 4
        | Down_left -> 5
        | Down_right -> 6
      in
      (6 * way by) + arc
  in
  let stairs =
    match status.stairs with
    | None -> "0"
    | Some (x, y) -> "1" ^ place x y
  in
  let task =
    match status.task with
    | No_task -> "0"
    | task -> "1" ^ bits 32 (Repair.encode_task task)
  in
  let kind : View.tile -> int = function
    | Floor -> 1
    | Wall -> 2
    | Glass -> 3
    | Flare_light -> 4
    | Fuse_light -> 5
    | Daylight -> 6
    | Stairs_up -> 7
    | Stairs_down -> 8
    | Exit_closed -> 9
    | Exit_open -> 10
    | Shelf -> 11
    | Barricade { planks } -> 11 + planks
    | Tracks { freshness } -> 14 + freshness
    | Generator { lamps } -> 18 + Sides.to_int lamps
    | Human | Zombie | Blind_zombie -> failwith "not a ground"
  in
  let grounds = Hashtbl.create 100
  and people = Buffer.create 100 in
  Hashtbl.replace grounds (0, 0) (kind status.under);
  let someone x y letter =
    Buffer.add_string people ("1" ^ letter ^ if x = 0 && y = 0 then "0" else "1" ^ place x y)
  in
  View.iter view ~f:(fun ~x ~y tile ->
    match tile with
    | Human -> someone x y "0"
    | Zombie -> someone x y "10"
    | Blind_zombie -> someone x y "11"
    | tile -> Hashtbl.replace grounds (x, y) (kind tile));
  let at x y = Option.value (Hashtbl.find_opt grounds (x, y)) ~default:0 in
  let guess x y =
    (* Rows follow each other. *)
    let before x y = if x > -10 then at (x - 1) y else at 10 (y - 1) in
    let left = before x y
    and above = at x (y - 1)
    and corner = before x (y - 1) in
    let guess = if above = corner then left else if left = corner then above else left in
    if guess <= 2 then guess else 1
  in
  let good = ref 0
  and text = Buffer.create 500 in
  for y = -10 to 10 do
    for x = -10 to 10 do
      let tile = at x y
      and guess = guess x y in
      if tile = guess
      then incr good
      else (
        Buffer.add_string text (number !good);
        good := 0;
        Buffer.add_string
          text
          (if tile > 2
           then "1" ^ number (tile - 3)
           else if tile = (guess + 1) mod 3
           then "00"
           else "01"))
    done
  done;
  (* Nothing is after a surprise in the last cell. *)
  if !good > 0 || at 10 10 = guess 10 10 then Buffer.add_string text (number !good);
  let all =
    String.concat
      ""
      [ number (View.floor view);
        motion;
        (if status.stage = Watching then "1" else "0");
        number status.needed;
        number status.danger;
        bits 16 status.seconds_left;
        number status.catches;
        number status.countdown;
        number
          (match status.flare with
           | No_flare -> 0
           | Kept -> 1
           | In_range -> 2
           | Urgent -> 3);
        number noise;
        number scent;
        stairs;
        task;
        Buffer.contents text;
        Buffer.contents people;
        "0"
      ]
  in
  let all = all ^ String.make (-String.length all land 7) '0' in
  "U"
  ^ String.init (String.length all / 8) (fun i ->
    Char.chr (int_of_string ("0b" ^ String.sub all (8 * i) 8)))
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
       View.iter view ~f:(fun ~x ~y _ ->
         if abs x > 10 || abs y > 10 then fail "impossible position" message);
       if int 4 = 0 && update_of_view view <> message then fail "not the format" message;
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

let builder = View.Builder.create ()

let random_view () =
  let tiles =
    [| View.Floor; Wall; Glass; Stairs_up; Stairs_down; Exit_closed; Exit_open; Daylight;
       Generator { lamps = Option.get (Sides.of_int (int 81)) }; Shelf;
       Barricade { planks = 1 + int 3 }; Tracks { freshness = 1 + int 3 }; Fuse_light;
       Flare_light
    |]
  in
  (* From nothing to all that can be seen, and from mostly floor to anything. *)
  let seen = int 442
  and strange = 1 + int 14 in
  let all = List.init 441 (fun i -> ((i mod 21) - 10, (i / 21) - 10)) in
  let grounds =
    List.filter_map
      (fun (x, y) ->
        if int 441 < seen && (x, y) <> (0, 0) then Some (x, y, tiles.(int strange)) else None)
      all
  and people =
    List.init
      (if int 50 = 0 then 441 else int 6)
      (fun i ->
        let x, y = if i = 0 then (0, 0) else (int 21 - 10, int 21 - 10) in
        (x, y, [| View.Human; Zombie; Blind_zombie |].(int 3)))
  in
  let floor = if int 10 = 0 then int 65_536 else int 50 in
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
  and needed = int (if int 2 = 0 then 3 else 65_536)
  and danger = int 4
  and seconds_left = int 65_536
  and catches = int (if int 2 = 0 then 2 else 65_536)
  and countdown = int 256
  and under = tiles.(int 14) in
  View.Builder.set_status builder stage ~needed ~danger ~seconds_left ~catches ~countdown;
  let flare = [| View.No_flare; Kept; In_range; Urgent |].(int 4) in
  View.Builder.set_flare builder flare;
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
  (* In any order, but for people. *)
  let add (x, y, tile) = View.Builder.add builder ~x ~y tile in
  let some, others = List.partition (fun _ -> int 2 = 0) ((0, 0, under) :: grounds) in
  List.iter add others;
  List.iter add people;
  List.iter add some;
  let view = View.Builder.finish builder in
  let read = ref [] in
  View.iter view ~f:(fun ~x ~y tile -> read := (x, y, tile) :: !read);
  if List.rev !read <> grounds @ people || View.floor view <> floor || View.motion view <> motion
     || View.status view
        <> { stage; needed; danger; noise; scent; stairs; seconds_left; under; catches;
             countdown; flare; task }
  then failwith "view changed";
  if int 4 = 0 && update_of_view view <> "U" ^ View.to_string view then failwith "not the format";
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
               first_zombies = count ();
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
      View.Builder.start builder ~floor:0;
      match View.Builder.add builder ~x ~y Floor with
      | () -> failwith "a position that doesn't fit was accepted"
      | exception Invalid_argument _ -> ())
    [ (11, 0); (0, 11); (-11, 0); (0, -11); (max_int, 0); (min_int, 0) ]
;;

let messages ~part () =
  (* For each part to try others. *)
  for _ = 1 to part * 1_000_000 do
    ignore (Random.State.bits rng : int)
  done;
  for _ = 1 to 25_000 do
    let message = random_message () in
    let before = !accepted in
    attack_all message;
    if !accepted = before then fail "refused a valid message" message;
    let damaged = damage message in
    attack_all damaged;
    if damaged <> "" then attack_all (damage damaged);
    attack_all ((if int 2 = 0 then "J" else "U") ^ random_string (int 30))
  done
;;

let () =
  Parallel.run
    "fuzz"
    (( "simple",
       fun () ->
         too_far_is_refused ();
         every_short_message ();
         List.iter
           attack_all
           [ "J0x10"; "J1_000"; "J+1"; "J-1"; "J01"; "J 1"; "J99999999999999999999"; "J0b1";
             "J0u1"
           ] )
     :: List.init 4 (fun part -> (Printf.sprintf "messages %d" part, messages ~part)))
;;
