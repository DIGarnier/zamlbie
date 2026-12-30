(* Someone who finds their way with what they see and remember, as nobody tells them. *)

open Zamlbie_core

let steps : (Game.move * int * int) list =
  [ (`Up, 0, -1); (`Down, 0, 1); (`Left, -1, 0); (`Right, 1, 0) ]
;;

(* Goes to what matters as soon as it was seen, or else to the nearest place that was not. When
   there is nothing left on a floor, any staircase will do. *)
let next ~rng scene : Game.move option =
  let is_open = (Scene.status scene).needed = 0 in
  let known (x, y) = Scene.remembered scene ~x ~y in
  let around (x, y) = List.map (fun (move, dx, dy) -> (move, (x + dx, y + dy))) steps in
  let is_free cell =
    match known cell with
    | Some (Scene.Floor | Daylight | Fuse_light | Flare_light | Shelf | Barricade _ | Tracks _) -> true
    | Some (Exit_open | Stairs_up | Stairs_down | Wall | Glass | Generator _ | Exit_closed)
    | None -> false
  in
  (* The first step to the nearest cell that is like that, and how far it is. *)
  let towards is_goal =
    let seen = Hashtbl.create 200
    and queue = Queue.create () in
    let push first count cell =
      if not (Hashtbl.mem seen cell)
      then (
        Hashtbl.add seen cell ();
        Queue.push (first, count, cell) queue)
    in
    let rec search () =
      match Queue.take_opt queue with
      | None -> None
      | Some (first, count, cell) when is_goal cell -> Some (first, count)
      | Some (first, count, cell) ->
        if count = 0 || is_free cell
        then
          List.iter
            (fun (move, next) ->
              push (Some (Option.value first ~default:move)) (count + 1) next)
            (around cell);
        search ()
    in
    push None 0 (0, 0);
    search ()
  in
  let is_by is cell = is_free cell && List.exists (fun (_, next) -> is (known next)) (around cell) in
  let matters cell =
    if is_open
    then known cell = Some Exit_open
    else
      (cell = (0, 0) || is_free cell)
      && List.exists
           (fun (_, next) ->
             match known next with
             | Some (Generator { lamps }) -> not (Sides.works lamps)
             | _ -> false)
           (around cell)
  in
  let is_staircase cell =
    cell <> (0, 0)
    &&
    match known cell with
    | Some Stairs_down -> true
    (* The exits are at the bottom. *)
    | Some Stairs_up -> not is_open
    | _ -> false
  in
  let first_of goals = List.find_map towards goals in
  let to_stairs =
    if is_open && Scene.floor scene > 0
    then [ is_staircase; is_by Option.is_none ]
    else [ is_by Option.is_none; is_staircase ]
  in
  match first_of (matters :: to_stairs) with
  | Some (move, _) -> move
  | None ->
    let free = List.filter (fun (_, cell) -> is_free cell) (around (0, 0)) in
    if free = [] then None else Some (fst (List.nth free (Random.State.int rng (List.length free))))
;;
