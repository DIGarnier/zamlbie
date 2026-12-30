(** What people look like. They are drawn as {!Tile}s are, but anywhere. *)

open struct
  (* One letter per pixel, which is twice as high as wide. A dot is transparent, and ['t'] is
     for a shirt. As a character of the terminal has only two colours, they look best when no
     four pixels that are in the same one have more. Zombies raise their arms. *)
  let human = [| "..hhhh.."; "..ssss.."; ".tttttt."; "tttTTttt"; "..bbbb.."; "..b..b.." |]
  let zombie = [| "..gggg.."; "g.egge.g"; "g.gggg.g"; "ttqqqqtt"; ".tqqqqt."; "..d..d.." |]

  (* With their arms over their eyes. *)
  let blind_zombie =
    [| "..gggg.."; ".wwwwww."; ".gggggg."; "..qqqq.."; ".tqqqqt."; "..d..d.." |]
  ;;

  let pattern (role : Game.role) ~is_blind =
    match role with
    | Human -> human
    | Zombie -> if is_blind then blind_zombie else zombie
  ;;

  let gold () = Light.rgb 250 206 70

  (* How well lit they must be, out of 100. *)
  let least = 65

  let shirt (role : Game.role) ~is_player =
    if is_player
    then gold ()
    else (
      match role with
      | Human -> Light.rgb 58 112 214
      | Zombie -> Light.rgb 196 206 200)
  ;;

  let ink role ~is_player letter =
    match letter with
    | 't' -> shirt role ~is_player
    | 'T' -> Light.scale 0.8 (shirt role ~is_player)
    | 'h' -> Light.rgb 70 44 30
    | 's' -> Light.rgb 238 190 150
    | 'b' -> Light.rgb 44 54 74
    | 'g' -> Light.rgb 158 196 122
    | 'q' -> Light.rgb 170 14 20
    | 'e' -> Light.rgb 255 40 30
    | 'w' -> Light.rgb 214 232 190
    | _ -> Light.rgb 38 34 38
  ;;
end

(** The row of their feet, in the cell where they stand, and the first one of their head. *)
let feet = 2

let head = feet + 1 - Array.length human

(** How solid they are where something that matters is behind them, or under their feet. *)
let see_through = 0.6

(** Their shadow, or a ring of light under the player. *)
let draw_marker ~is_player (paint @ local) =
  let[@inline] dot ~dx ~dy ~opacity color =
    paint #{ Tile.dx; dy; plan = Tile.whole; least = 100; opacity; color }
  in
  for dx = 0 to Cells.width - 1 do
    let is_end = dx < 2 || dx >= Cells.width - 2 in
    if is_player && is_end
    then dot ~dx ~dy:feet ~opacity:#0.8 (gold ())
    else dot ~dx ~dy:feet ~opacity:#0.45 (Light.rgb 0 0 0);
    if is_player && not is_end then dot ~dx ~dy:(feet + 1) ~opacity:#0.8 (gold ())
  done
;;

let draw role ~is_blind ~is_player (paint @ local) =
  let pattern = pattern role ~is_blind in
  for row = 0 to Array.length pattern - 1 do
    let line = pattern.(row) in
    for column = 0 to String.length line - 1 do
      let letter = line.[column] in
      if letter <> '.'
      then (
        let dx = 2 + column
        and dy = head + row
        (* Eyes shine in the dark. *)
        and least = if letter = 'e' then 100 else least
        and color = ink role ~is_player letter in
        paint #{ Tile.dx; dy; plan = Tile.whole; least; opacity = #1.; color })
    done
  done
;;

(** What they look like anywhere else than in the lab: [f] gets the colour of each of their
    pixels, which are twice as high as wide. *)
let iter role ~is_player f =
  Array.iteri
    (fun y line ->
      String.iteri
        (fun x letter ->
          if letter <> '.' then f ~x ~y (Light.to_color (ink role ~is_player letter)))
        line)
    (pattern role ~is_blind:false)
;;

(** For {!iter}, in pixels. *)
let width = String.length human.(0)

let height = Array.length human
