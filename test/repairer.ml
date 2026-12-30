(* Someone who knows how to repair a generator, from what they see. *)

open Zamlbie_core

type next =
  | Go of Game.move
  | Pull
  | Stay  (** It is being pulled. *)
  | Put of Panel.t

let steps : (Game.move * (int * int)) list =
  [ (`Up, (0, -1)); (`Down, (0, 1)); (`Left, (-1, 0)); (`Right, (1, 0)) ]
;;

let solved panel = List.fold_left Panel.press panel (Panel.solution panel)

(* None if there is no broken generator around, or nothing to do. *)
let next view =
  let around = Hashtbl.create 200 in
  View.iter view ~f:(fun ~x ~y tile ->
    match (tile : View.tile) with
    | Human | Zombie -> ()
    | _ -> Hashtbl.replace around (x, y) tile);
  let near = ref None in
  for y = -1 to 1 do
    for x = -1 to 1 do
      match Hashtbl.find_opt around (x, y) with
      | Some (Generator { lamps }) when not (Sides.works lamps) -> near := Some (x, y, lamps)
      | _ -> ()
    done
  done;
  let { View.task; under; _ } = View.status view in
  Hashtbl.replace around (0, 0) under;
  match !near with
  | None -> None
  | Some (x, y, lamps) ->
    let place side = (x + Sides.dx side, y + Sides.dy side) in
    let is_here side = place side = (0, 0) in
    let solution = Sides.solution lamps in
    let dark = List.filter (fun side -> Sides.get lamps side = Dark) Sides.all in
    (match task with
     | Panel panel -> Some (Put (solved panel))
     | Breaker (Mine _) -> Some Stay
     | Breaker _ when List.exists is_here solution -> Some Pull
     | Breaker _ | No_task ->
       (* One can only tell which it is from next to it. *)
       let is_breaker = task <> No_task || not (List.exists is_here Sides.all) in
       let goals = List.map place (if is_breaker then solution else dark) in
       let queue = Queue.create ()
       and seen = Hashtbl.create 50 in
       let is_free cell =
         match Hashtbl.find_opt around cell with
         | Some (View.Floor | Daylight | Fuse_light | Flare_light | Shelf | Barricade _ | Tracks _) -> true
         | _ -> false
       in
       List.iter (fun (move, cell) -> Queue.push (move, cell) queue) steps;
       let rec search () =
         match Queue.take_opt queue with
         | None -> None
         | Some (move, cell) when List.mem cell goals && is_free cell -> Some (Go move)
         | Some (move, ((x, y) as cell)) ->
           if is_free cell && not (Hashtbl.mem seen cell)
           then (
             Hashtbl.add seen cell ();
             List.iter (fun (_, (dx, dy)) -> Queue.push (move, (x + dx, y + dy)) queue) steps);
           search ()
       in
       search ())
;;
