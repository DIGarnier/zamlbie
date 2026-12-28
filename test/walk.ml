(** Someone who plays alone and goes anywhere, always the same way for the same seed. It
    also runs in a browser, so it only needs what does no I/O. *)

let steps : (Game.move * int * int) list =
  [ (`Up, 0, -1); (`Down, 0, 1); (`Left, -1, 0); (`Right, 1, 0) ]
;;

(* Calls [f] with each scene of [views] views in a row, over several games if needed. *)
let walk ~seed ~views f =
  let rng = Random.State.make [| seed |] in
  let rules =
    Result.get_ok (Rules.validate { Rules.default_config with time_limit = 60 })
  in
  let practice = Practice.start ~rng rules in
  let rec go left ~before ~last =
    if left > 0
    then (
      match Practice.now practice with
      | Waiting _ | Game_over _ ->
        Practice.obey practice Ready;
        go left ~before:None ~last
      | Update view ->
        let scene = Scene.of_view ?before view in
        f scene ~is_next:(Option.is_some before);
        let is_free (_, x, y) =
          not (Tile.is_solid (Scene.ground scene ~x ~y))
        in
        let next =
          match List.filter is_free steps with
          | _ when is_free last && Random.State.int rng 5 > 0 -> last
          | [] -> last
          | free -> List.nth free (Random.State.int rng (List.length free))
        in
        let move, _, _ = next in
        Practice.obey practice (Move move);
        if Random.State.int rng 8 = 0 then Practice.obey practice Act;
        Practice.tick practice;
        go (left - 1) ~before:(Some scene) ~last:next)
  in
  go views ~before:None ~last:(List.hd steps)
;;
