(** What players feel without seeing it, on the edges of the screen. *)

(** How many seconds it takes to come or go. *)
let fades = 0.45

(** The middle of an arc, clockwise from the right. *)
let degrees : View.arc -> float = function
  | Right -> 0.
  | Down_right -> 60.
  | Down_left -> 120.
  | Left -> 180.
  | Up_left -> 240.
  | Up_right -> 300.
;;

(** The colour of the staircase to take. Red would be lost among the lights of the alarm. *)
let light_of_stairs () = Light.rgb 40 226 255

(** How far it goes around the middle of the cell, in pixels as wide as high. *)
let radius_of_stairs = 20.

open struct
  let cloud = Noise.cloud
  let rise k ~low ~high = Unboxed.to_float (Noise.rise k ~low ~high)
  let blood () = Light.rgb 200 16 24

  (* Covers the picture with a colour, as much as [amount] tells from 0 to 1. It is given where a
     place is, from -1 to 1 on both axes, and is the same for the two pixels that are side by
     side in a character: it is too blurred to tell. *)
  let cover canvas ~color (amount @ local) =
    let columns = Canvas.width canvas / 2
    and height = Canvas.height canvas in
    for y = 0 to height - 1 do
      let from_middle_y = (float ((2 * y) + 1) /. float height) -. 1. in
      for column = 0 to columns - 1 do
        let from_middle_x = (float ((2 * column) + 1) /. float columns) -. 1. in
        let amount = amount ~x:from_middle_x ~y:from_middle_y in
        if amount > 0.004
        then (
          let opacity = Float.min 0.95 amount in
          Canvas.paint canvas ~x:(2 * column) ~y ~opacity (color ());
          Canvas.paint canvas ~x:((2 * column) + 1) ~y ~opacity (color ()))
      done
    done
  ;;

  (* What a zombie smells drifts in like smoke from a sixth of the edges of the screen, the
     one it comes from. [time] is in seconds. *)
  let draw_scent canvas ~time ~strength arc =
    let middle = degrees arc in
    let width = float (Canvas.width canvas / 2)
    and height = float (Canvas.height canvas) in
    if strength > 0.
    then
      cover canvas ~color:blood (fun ~x ~y ->
        let from_middle = Float.hypot x y in
        if from_middle <= 0.6
        then 0.
        else (
          let turn =
            (Float.atan2 (y *. height) (x *. width) *. 180. /. Float.pi) -. middle
          in
          let turn = turn -. (360. *. Float.round (turn /. 360.)) in
          if Float.abs turn >= 45.
          then 0.
          else (
            (* It goes to the middle, and curls on its way. *)
            let along = turn /. 20.
            and inwards = (from_middle *. 3.2) +. (0.7 *. time) in
            let curl = cloud along inwards (0.5 *. time) -. 0.5 in
            let thick =
              cloud (along +. (0.9 *. curl) +. 40.) (inwards +. (0.6 *. curl)) (0.35 *. time)
            in
            let sideways = 1. -. rise (Float.abs (turn +. (18. *. curl))) ~low:0. ~high:40.
            and near_edge =
              rise (from_middle +. (0.35 *. (thick -. 0.5))) ~low:0.62 ~high:1.15
            in
            strength *. sideways *. near_edge *. (0.7 +. (0.6 *. thick)))))
  ;;

  (* How strong a heart beats, from 0 to 1: twice in a row, then it rests. The closer the
     zombies, the shorter the rest. *)
  let beat ~time danger =
    let period = if danger >= 3 then 0.6 else if danger = 2 then 0.85 else 1.1 in
    let now = Float.rem time period in
    let pulse ~at =
      let since = now -. at in
      if since < 0. then rise since ~low:(-0.09) ~high:0. else Float.exp (-.since /. 0.13)
    in
    Float.max (Float.max (pulse ~at:0.) (pulse ~at:period)) (0.7 *. pulse ~at:0.23)
  ;;
end

open struct
  (* From one that was there to one that is there now, as time goes by. *)
  let between before now ~age draw =
    let come = rise age ~low:0. ~high:fades in
    match (before, now) with
    | Some before, Some now when before = now -> draw ~strength:1. now
    | before, now ->
      Option.iter (draw ~strength:(1. -. come)) before;
      Option.iter (draw ~strength:come) now
  ;;
end

(** Where the scents of a scene come from and how strong they are, from 0 to 1, if there are
    any. There can be two when one replaces the other. [age] is for how many seconds the
    scene has been shown. *)
let scents scene ~age draw = between (Scene.scent_before scene) (Scene.scent scene) ~age draw

(** The same for the staircase that a lost zombie should take, in cells from the player. It
    glows even where they have never been, and breathes. *)
let stairs scene ~age ~time draw =
  let breath = 0.5 -. (0.5 *. Float.cos (time *. 2. *. Float.pi /. 1.5)) in
  between
    (Scene.stairs_before scene)
    (Scene.status scene).stairs
    ~age
    (fun ~strength place -> draw ~strength:(strength *. (0.45 +. (0.45 *. breath))) place)
;;

(** What there is of it at a place, from 0 to 1, in pixels from the middle: a staircase inside
    a ring, for those who don't see the real one to know what is there. *)
let sign_of_stairs ~x ~y =
  let x = x /. radius_of_stairs
  and y = y /. radius_of_stairs in
  let half = 0.33 in
  let step = Float.of_int (Float.to_int (3. *. (x +. half) /. (2. *. half))) +. 1. in
  if Float.abs x < half && y < half && y > half -. (step *. 2. *. half /. 3.)
  then 1.
  else (
    let distance = Float.hypot x y in
    (0.12 +. (0.88 *. rise distance ~low:0.5 ~high:0.68))
    *. (1. -. rise distance ~low:0.7 ~high:1.))

(** How red the edges of the screen are when zombies are near, from 0 to 1, and how much they
    close in. *)
let heartbeat scene ~age ~time =
  let come = rise age ~low:0. ~high:fades in
  let before = Scene.danger_before scene
  and now = (Scene.status scene).danger in
  let between f = f before +. ((f now -. f before) *. come) in
  let strength =
    between (fun danger ->
      float danger /. float View.max_danger *. (0.4 +. (0.45 *. beat ~time danger)))
  and squeeze =
    between (fun danger -> if danger = 0 then 0. else 0.07 *. beat ~time danger)
  in
  #(strength, squeeze)
;;

(** The light that a flare leaves in the eyes, or that burns before it, from 0 to 1. *)
let flicker ~time = Noise.noise (9. *. time) 3.5 0.5

(** How strongly the floor blinks before a flare lights. *)
let blink ~time = 0.5 -. (0.5 *. Float.cos (time *. 2. *. Float.pi *. 2.5))

(** How full of light the eyes of a blind zombie still are, from 0 to 1. *)
let blindness scene =
  if (Scene.player scene).is_blind
  then (
    let left = float (Scene.status scene).countdown /. (Rules.blind_for -. Rules.flees_for) in
    if left > 1. then 1. else 0.75 *. left)
  else 0.
;;

let draw_blindness canvas (scene : Scene.t) ~time =
  let strength = blindness scene in
  if strength > 0.
  then
    cover
      canvas
      ~color:(fun () -> Light.rgb 226 236 244)
      (fun ~x ~y ->
        let thick = cloud ((1.7 *. x) +. 5.) ((1.7 *. y) +. 5.) (0.4 *. time) in
        let near_edge =
          rise (Float.hypot x y +. (0.3 *. (thick -. 0.5))) ~low:0.05 ~high:0.75
        in
        0.85 *. strength *. near_edge)
;;

(** The scent of someone, that a zombie follows. *)
let draw_scents canvas scene ~age ~time =
  scents scene ~age (fun ~strength arc -> draw_scent canvas ~time ~strength arc)
;;

let draw_heartbeat canvas scene ~age ~time =
  let #(strength, squeeze) = heartbeat scene ~age ~time in
  if strength > 0.
  then
    cover canvas ~color:blood (fun ~x ~y ->
      let from_middle = Float.hypot x y in
      if from_middle <= 0.5
      then 0.
      else (
        let thick = cloud ((2.6 *. x) +. 9.) ((2.6 *. y) +. 9.) (0.6 *. time) in
        let near_edge =
          rise (from_middle +. squeeze +. (0.3 *. (thick -. 0.5))) ~low:0.8 ~high:1.4
        in
        strength *. near_edge *. (0.75 +. (0.5 *. thick))))
;;
