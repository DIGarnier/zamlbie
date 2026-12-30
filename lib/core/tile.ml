(** What each cell of the lab is made of, seen from above and a little from the front, so
    that walls have a height. What is made of many cells, such as walls, floors or a row of
    racks, is drawn as one thing: the shape of a cell depends on those around it.

    Colours are those of things in full light. Whoever paints them, on a terminal or in a
    browser, lights them. *)

(** What people can't walk through, and has the height of a wall. *)
let is_solid = function
  | Some (Scene.Wall | Glass) -> true
  | Some (Floor | Stairs_up | Stairs_down | Generator _ | Exit_closed | Exit_open
        | Daylight | Fuse_light | Flare_light | Shelf | Barricade _ | Tracks _)
  | None -> false
;;

open struct
  let cell_width = Cells.width
  let cell_height = Cells.height

  (* As high as a cell is deep: what a wall hides is exactly the cell behind it. *)
  let wall_height = cell_height

  (* The height of a wall that would otherwise hide something the player sees. *)
  let low_wall_height = 1

  (* It still shows its front: nothing else tells that it stands on the floor. *)
  let low_face = 2
  let[@inline] light ({ r; g; b } : Theme.color) = Light.rgb r g b
  let black () = Light.rgb 0 0 0
  let glass_pane () = Light.rgb 84 176 244
  let glass_glint () = Light.rgb 214 240 255
  let steel () = Light.rgb 60 124 154
  let lamp_on () = Light.rgb 255 214 96
  let lamp_off () = Light.rgb 34 32 42
  let lamp_dark () = Light.rgb 206 30 34
  let sunlight () = Light.rgb 255 232 150
  let burning () = Light.rgb 255 122 20
  let blinding () = Light.rgb 236 246 255
  let spilled () = Light.rgb 60 200 120
  let bloody () = Light.rgb 236 36 40
  let dried_blood () = Light.rgb 104 8 14

  (* One letter per pixel, which is twice as high as wide. A dot is transparent. As a
     character of the terminal has only two colours, they look best when no four pixels that
     are in the same one have more.

     Steps from the side: some rise above the floor, and the others go down into a dark hole. *)
  let stairs_up =
    [| "........uuuu";
       "........UUUU";
       "....uuuuUUUU";
       "....UUUUUUUU";
       "uuuuUUUUUUUU";
       "UUUUUUUUUUUU"
    |]
  ;;

  let stairs_down = [| "vvvkkkkkkkkk"; "YYYvvvkkkkkk"; "kkkYYYvvvkkk"; "kkkkkkYYYvvv" |]

  (* A little higher than its cell, to show above the head of who repairs it. The lamps go
     in the first row. *)
  let generator =
    [| "............";
       "HMMMMMMMMMMS";
       "HMMxxxxxxMMS";
       "HMxyxxxxyxMS";
       "HMMxxxxxxMMS";
       "DDDDDDDDDDDD"
    |]
  ;;

  (* A rack of jars that leaves the way open: from the side when it stands by a doorway that
     goes up and down, and against the wall behind for the others. *)
  let shelf_from_the_side = [| "wwwww"; "wojJw"; "wojJw"; "wwwww"; "wocCw"; "wocCw"; "DDDDD" |]

  (* As high as the other, it would hide more than a wall. *)
  let low_shelf_behind = [| "wwwwwwwwwwww"; "wojJocCojJow"; "DDDDDDDDDDDD" |]

  let shelf_behind =
    [| "wwwwwwwwwwww";
       "wojJocCojJow";
       "wojJocCojJow";
       "wwwwwwwwwwww";
       "wocCojJocCow";
       "DDDDDDDDDDDD"
    |]
  ;;

  (* Once it has fallen, right across. There is less and less of it as zombies break it. *)
  let fallen_shelf =
    [| [| "ww....j..Cww"; "DwwC.wwJ.wwD"; "DDDDDwwDDDDD" |];
       [| "www......jww"; "wojwww.wwwCw"; "wwwwocCwojww"; "DDDwwwwwwDDD" |];
       [| "wwww........"; "wojJwwww...."; "wwwwocCowwww"; "wcCowwwojJow"; "DwwwwocCwwww"; "DDDDDwwwwwDD" |]
    |]
  ;;

  (* Doors as high as the walls, in a frame that is red as long as they are shut. Then it is
     green, and the light of the day is behind. *)
  let closed_door =
    [| "RRRRRRRRRRRR";
       "RRiiikkiiiRR";
       "RRiuikkiuiRR";
       "RRiuikkiuiRR";
       "RRiiikkiiiRR";
       "RRWWWkkWWWRR";
       "RRiiikkiiiRR";
       "RRiiikkiiiRR"
    |]
  ;;

  let open_door =
    [| "GGGGGGGGGGGG";
       "GGLLLLLLLLGG";
       "GGLLLLLLLLGG";
       "GGLLLLLLLLGG";
       "GGLLLLLLLLGG";
       "GGLLLLLLLLGG";
       "GGllllllllGG";
       "GGllllllllGG"
    |]
  ;;

  (* What shows of them when they would hide something, or someone. *)
  let low_closed_door = [| "RRRRRRRRRRRR"; "RRiuikkiuiRR"; "RRWWWkkWWWRR"; "RRiiikkiiiRR" |]
  let low_open_door = [| "GGGGGGGGGGGG"; "GGLLLLLLLLGG"; "GGLLLLLLLLGG"; "GGllllllllGG" |]

  let[@zero_alloc] ink = function
    | 'h' -> Light.rgb 70 44 30
    | 's' -> Light.rgb 238 190 150
    | 'b' -> Light.rgb 44 54 74
    | 'd' -> Light.rgb 38 34 38
    | 'g' -> Light.rgb 158 196 122
    | 'q' -> Light.rgb 170 14 20
    | 'e' -> Light.rgb 255 40 30
    | 'w' -> steel ()
    | 'j' -> Light.rgb 130 255 184
    | 'J' -> Light.rgb 62 200 124
    | 'c' -> Light.rgb 60 206 188
    | 'C' -> Light.rgb 26 142 130
    | 'o' -> Light.rgb 22 32 38
    | 'u' -> Light.rgb 92 232 248
    | 'v' -> Light.rgb 255 178 84
    | 'U' -> Light.rgb 22 100 118
    | 'Y' -> Light.rgb 176 100 34
    | 'm' -> Light.rgb 150 156 170
    | 'i' -> Light.rgb 74 80 96
    | 'R' -> Light.rgb 230 36 32
    | 'W' -> Light.rgb 255 244 240
    | 'G' -> Light.rgb 40 214 104
    | 'L' -> Light.rgb 236 248 255
    | 'l' -> sunlight ()
    | 'H' -> Light.rgb 140 168 210
    | 'M' -> Light.rgb 98 122 164
    | 'S' -> Light.rgb 64 82 116
    | 'D' -> Light.rgb 32 40 54
    | 'x' -> lamp_off ()
    | 'y' -> Light.rgb 140 168 210
    | _ -> black ()
  ;;

  let is_open = function
    | Some (Scene.Floor | Stairs_up | Stairs_down | Generator _ | Exit_closed | Exit_open
          | Daylight | Fuse_light | Flare_light | Shelf | Barricade _ | Tracks _) -> true
    | Some (Wall | Glass) | None -> false
  ;;

  let is_exit = function
    | Some (Scene.Exit_closed | Exit_open) -> true
    | Some (Floor | Stairs_up | Stairs_down | Generator _ | Daylight | Fuse_light
          | Flare_light | Shelf | Barricade _
          | Tracks _ | Wall | Glass)
    | None -> false
  ;;

  (* How far in a round corner is from where a square one would be, in pixels, for a radius
     and a distance to the side that are also in pixels, but as wide as high. *)
  let[@inline] bend ~radius distance =
    if distance >= radius
    then 0
    else (
      let from_middle = radius -. distance in
      let straight = (radius *. radius) -. (from_middle *. from_middle) in
      Float.to_int (radius -. Float.sqrt straight +. 0.5))
  ;;
end

type pixel =
  #{ dx : int;  (** From the left back corner of the cell. *)
     dy : int;  (** It can be out of the cell: things have a height. *)
     plan : int;
     (** The row of the cell it stands on, for what fades into its neighbours, or {!whole}. *)
     least : int;
     (** How well lit it must be to be recognised, out of 100, without the colour of the
         light. It is 0 for what is lit as it should. *)
     opacity : float#;
     color : Light.t
   }

type paint = pixel -> unit

(** For what is seen or not, but never in part. *)
let whole = -1

(** The most rows of pixels that something has behind its cell, and in front of it. *)
let most_behind = cell_height + 4

let most_in_front = 3

(** How high are the things that nobody should hide, in pixels from the front of their
    cell. *)
let height_of_thing = function
  | Some (Scene.Stairs_down | Tracks _) -> cell_height
  | Some (Barricade { planks }) ->
    Int.max cell_height (Array.length fallen_shelf.(planks - 1))
  | Some Stairs_up -> Array.length stairs_up
  | Some (Generator _) -> Array.length generator
  | Some Shelf -> Array.length shelf_behind + cell_height - 1
  | Some (Exit_closed | Exit_open) -> Array.length open_door
  | Some (Floor | Daylight | Fuse_light | Flare_light | Wall | Glass) | None -> 0
;;

(** Whether people only let it through when they stand on it. Those in front of stairs would
    seem to be on them already. *)
let is_only_seen_under = function
  | Some (Scene.Stairs_up | Stairs_down) -> true
  | Some _ | None -> false
;;

(** All that a cell depends on, besides itself. *)
type lab =
  { known : Scene.ground option Cells.t;  (** At least two cells around it. *)
    decor : Decor.t;
    theme : Theme.t;
    floor : int;
    at_x : int;
    at_y : int;
    time_gone : float  (** From 0 to 1, for stains. *)
  }

let lab ?time_gone scene known =
  let #(at_x, at_y) = Scene.place scene ~x:0 ~y:0
  and floor = Scene.floor scene in
  { known;
    decor = Scene.decor scene;
    theme = Theme.of_floor floor;
    floor;
    at_x;
    at_y;
    time_gone = Option.value time_gone ~default:(Scene.time_gone scene)
  }
;;

include (struct
  (* What is lit as it should. *)
  let[@inline] lit (paint @ local) ~dx ~dy ~plan color =
    let plan = Int.max 0 (Int.min (cell_height - 1) plan) in
    paint #{ dx; dy; plan; least = 0; opacity = #1.; color } [@nontail]
  ;;

  (* Everything is clean at first, except for a few stains. They spread as time goes by, and
     so does dirt. *)
  let[@inline] stain decor cell ~time_gone ~bleeds ~dx ~dy color =
    let dx = dx / 2
    and dy = Int.max (-cell_height) (Int.min (cell_height - 1) dy) in
    let dirt =
      Noise.rise (Unboxed.to_float (Decor.dirt decor cell ~dx ~dy)) ~low:0.4 ~high:0.75
    in
    let color = Light.scale (1. -. (0.4 *. time_gone *. Unboxed.to_float dirt)) color in
    if not bleeds
    then color
    else (
      let blood = Unboxed.to_float (Decor.blood decor cell ~dx ~dy) in
      let start = 0.83 -. (0.22 *. time_gone) in
      if blood <= start
      then color
      else (
        let amount = Noise.rise blood ~low:start ~high:(start +. 0.05) in
        Light.mix
          color
          (dried_blood ())
          ~amount:(0.88 *. Unboxed.to_float amount) [@nontail]))
  ;;

  (* Shadows, from 1 where they start to 0. *)
  let[@inline] shadow distance =
    if distance >= 1.
    then #0.
    else (
      let k = 1. -. distance in
      Unboxed.float (k *. k))
  ;;

  (* Slabs are of three cells by two, and one row in two is shifted. There are as many as fit
     in the pattern of lights and stains. *)
  let slab_width = 3 * cell_width
  let slab_height = 2 * cell_height
  let around_width = View.pattern_width * cell_width
  let around_height = View.pattern_depth * cell_height
  let[@inline] shift_of_slabs row = row * 7 mod 6 * (cell_width / 2)

  let draw_floor { known; decor; theme; at_x; at_y; time_gone; _ } ~x ~y (paint @ local) =
    let at_x = at_x + x
    and at_y = at_y + y in
    let cell = Decor.cell ~x:at_x ~y:at_y in
    let solid dx dy = is_solid (Cells.get known ~x:(x + dx) ~y:(y + dy)) in
    let behind = solid 0 (-1)
    and left = solid (-1) 0
    and right = solid 1 0 in
    let corner = solid (-1) (-1) && (not behind) && not left in
    (* The way between two walls has a sill, unless it is a corridor. *)
    let narrow_across dy = solid (-1) dy && solid 1 dy
    and narrow_down dx = solid dx (-1) && solid dx 1 in
    let sill_across = narrow_across 0 && not (narrow_across (-1) || narrow_across 1)
    and sill_down = narrow_down 0 && not (narrow_down (-1) || narrow_down 1) in
    for dy = 0 to cell_height - 1 do
      for dx = 0 to cell_width - 1 do
        let place_y = Noise.wrap ((at_y * cell_height) + dy) around_height in
        let row = place_y / slab_height in
        let place_x =
          Noise.wrap ((at_x * cell_width) + dx + shift_of_slabs row) around_width
        in
        let u = (float dx +. 0.5) /. 2.
        and v = float dy +. 0.5 in
        let dark =
          let[@inline] when_ is_there strength distance =
            if is_there
            then Unboxed.float (strength *. Unboxed.to_float (shadow distance))
            else #0.
          in
          let[@inline] most a b =
            if Unboxed.to_float a > Unboxed.to_float b then a else b
          in
          most
            (most (when_ behind 0.55 (v /. 3.)) (when_ left 0.3 (u /. 3.)))
            (most
               (when_ right 0.12 ((6. -. u) /. 3.))
               (when_ corner 0.16 (Float.sqrt ((u *. u) +. (v *. v)) /. 5.)))
        in
        let sill =
          if sill_across && (dy = 1 || dy = 2)
          then dy
          else if sill_down && dx >= 3 && dx < 9
          then if dx < 6 then 1 else 2
          else 0
        in
        let ground = light theme.ground in
        let color =
          match sill with
          | 1 -> Light.scale 1.12 ground
          | 2 -> Light.scale 0.86 ground
          | _ ->
            let is_joint =
              place_x mod slab_width = 0 || place_y mod slab_height = slab_height - 1
            in
            if is_joint
            then Light.scale 0.86 ground
            else (
              (* No two slabs are exactly alike. *)
              let chance = Unboxed.to_float (Noise.chance (place_x / slab_width) row 5) in
              Light.scale (1. +. (0.07 *. chance)) ground)
        in
        Light.scale (1. -. Unboxed.to_float dark) color
        |> stain decor cell ~time_gone ~bleeds:true ~dx ~dy
        |> lit paint ~dx ~dy ~plan:dy
      done
    done
  ;;

  (* A wall that would hide what is behind it is low. *)
  let is_low known ~x ~y =
    is_solid (Cells.get known ~x ~y) && is_open (Cells.get known ~x ~y:(y - 1))
  ;;

  (* Walls are one shape with round corners: each column of pixels starts and ends where it
     has to. Pipes run along their middle. *)
  let draw_wall ({ known; decor; theme; time_gone; _ } as lab) ~x ~y ~is_glass (paint @ local) =
    let cell = Decor.cell ~x:(lab.at_x + x) ~y:(lab.at_y + y)
    and at_x = lab.at_x + x in
    let known dx dy = Cells.get known ~x:(x + dx) ~y:(y + dy) in
    let solid dx dy = is_solid (known dx dy)
    and glass dx dy = known dx dy = Some Scene.Glass
    (* Doors must stay in line with walls. *)
    and free dx dy = is_open (known dx dy) && not (is_exit (known dx dy))
    and bare dx dy = known dx dy = Some Floor in
    let height = if is_open (known 0 (-1)) then low_wall_height else wall_height in
    (* What shows of the front is the same all along a wall, even where another one meets
       it. *)
    let face =
      if is_low lab.known ~x:(x - 1) ~y || is_low lab.known ~x:(x + 1) ~y
         || height = low_wall_height
      then low_face
      else height
    in
    (* Corners that stick out are cut, and those of rooms are filled. *)
    let cut_front_left = free (-1) 0 && free 0 1
    and cut_front_right = free 1 0 && free 0 1
    and cut_back_left = free (-1) 0 && free 0 (-1)
    and cut_back_right = free 1 0 && free 0 (-1)
    and fill_front_left = bare 0 1 && solid (-1) 1
    and fill_front_right = bare 0 1 && solid 1 1
    and fill_back_left = bare 0 (-1) && solid (-1) (-1)
    and fill_back_right = bare 0 (-1) && solid 1 (-1) in
    if cut_front_left || cut_front_right || cut_back_left || cut_back_right
    then draw_floor lab ~x ~y paint;
    let wall_behind = solid 0 (-1)
    and wall_on_the_left = solid (-1) 0
    and wall_on_the_right = solid 1 0
    and wall_in_front = solid 0 1 in
    (* The glass goes from wall to wall, and stops just before them. *)
    let is_alone =
      not (wall_behind || wall_on_the_left || wall_on_the_right || wall_in_front)
    in
    let is_pane ~row ~dx =
      let across = row = if height = low_wall_height then 2 else 1 in
      if dx < 2
      then across && (wall_on_the_left || is_alone) && (dx > 0 || glass (-1) 0)
      else if dx >= cell_width - 2
      then across && (wall_on_the_right || is_alone) && (dx < cell_width - 1 || glass 1 0)
      else if wall_on_the_left || wall_on_the_right || is_alone
      then
        across
        || dx >= 4
           && dx < cell_width - 4
           && ((row < 2 && wall_behind) || (row > 1 && wall_in_front && glass 0 1))
      else (* Between a wall behind it and one in front. *)
        dx >= 4 && dx < cell_width - 4 && (row > 0 || wall_behind)
    in
    let is_glint ~dx ~row =
      let along = ((lab.at_x + x) * cell_width) + dx
      and down = ((lab.at_y + y) * cell_height) + row in
      match Noise.wrap (along + (2 * down)) 24 with
      | 0 | 1 | 2 | 6 -> true
      | _ -> false
    in
    let filled = 2. in
    let[@inline] bends ~radius on_the_left on_the_right dx =
      let from_left = (float dx +. 0.5) /. 2. in
      Int.max
        (if on_the_left then bend ~radius from_left else 0)
        (if on_the_right then bend ~radius (6. -. from_left) else 0)
    in
    let front_at dx =
      cell_height
      - bends ~radius:2. cut_front_left cut_front_right dx
      + bends ~radius:filled fill_front_left fill_front_right dx
    and back_at dx =
      bends ~radius:2. cut_back_left cut_back_right dx
      - bends ~radius:filled fill_back_left fill_back_right dx
    in
    (* How much further it is on either side: lines go on that far, not to have holes where
       they bend. *)
    let step at dx =
      let here = at dx in
      let left = if dx = 0 then here else at (dx - 1)
      and right = if dx = cell_width - 1 then here else at (dx + 1) in
      Int.max left right - here
    in
    (* What is in front can hide the glass of a low one, but for what stands up. It can be
       seen through. *)
    if is_glass && height = low_wall_height && (wall_in_front || is_exit (known 0 1))
    then
      for dy = -3 to -2 do
        for dx = 2 to cell_width - 3 do
          paint #{ dx; dy; plan = 0; least = 70; opacity = #0.5; color = glass_pane () }
        done
      done;
    for dx = 0 to cell_width - 1 do
      let from_left = (float dx +. 0.5) /. 2. in
      let from_right = 6. -. from_left in
      let front = front_at dx
      and back = back_at dx in
      let front_step = Int.max 0 (step front_at dx)
      and back_step = Int.max 0 (step back_at dx) in
      for dy = back - height to front - 1 - face do
        let row = dy + height in
        let is_rim =
          (dy - back + height <= back_step && not wall_behind)
          || (dx < 2 && not wall_on_the_left)
        and is_far_rim = dx >= cell_width - 2 && not wall_on_the_right in
        let plan = row * cell_height / (cell_height + height - face)
        and edge =
          (* All that shows of a low one behind something tall. *)
          if is_glass
          then Light.mix (light theme.wall_edge) (glass_pane ()) ~amount:0.75
          else light theme.wall_edge
        in
        let[@inline] shown ~least color =
          let plan = Int.max 0 (Int.min (cell_height - 1) plan) in
          paint #{ dx; dy; plan; least; opacity = #1.; color }
        in
        if is_rim
        then shown ~least:50 (Light.scale 0.6 edge)
        else if is_far_rim
        then shown ~least:40 (Light.scale 0.5 edge)
        else if is_glass && is_pane ~row ~dx
        then shown ~least:70 (if is_glint ~dx ~row then glass_glint () else glass_pane ())
        else
          stain decor cell ~time_gone ~bleeds:false ~dx ~dy (light theme.wall_top)
          |> lit paint ~dx ~dy ~plan
      done;
      if not wall_in_front
      then (
        (* Panels are of three cells. Some have a vent. *)
        let place = Noise.wrap ((at_x * cell_width) + dx) around_width in
        let panel = place / slab_width
        and inside = place mod slab_width
        and edge = light theme.wall_edge in
        let has_vent = Unboxed.to_float (Noise.chance panel 7 (lab.floor)) > 0.6 in
        let is_vent = has_vent && inside >= 14 && inside < 22 in
        let shade =
          if cut_front_left && from_left < 2.5
          then 1.08
          else if cut_front_right && from_right < 2.5
          then 0.66 +. (0.12 *. from_right)
          else 1.
        in
        for row = 0 to face - 1 do
          let dy = front - face + row in
          let panel = light theme.wall_face in
          let color =
            match row with
            | _ when is_glass && dx >= 2 && dx < cell_width - 2 && row < face - 1 ->
              if is_glint ~dx ~row then glass_glint () else glass_pane ()
            (* The light falls on the top of it. *)
            | 0 -> Light.scale 0.55 edge
            | _ when face = low_face -> panel
            | _ when row >= 1 && row <= 1 + front_step -> light theme.stripe
            | 3 -> Light.scale 0.5 panel
            | 2 when is_vent -> Light.scale (if inside land 2 = 0 then 0.42 else 0.7) panel
            | _ -> if inside = 0 then Light.scale 0.78 panel else panel
          in
          Light.scale shade color
          |> stain decor cell ~time_gone ~bleeds:true ~dx ~dy
          |> lit paint ~dx ~dy ~plan:dy
        done)
    done
  ;;

  (* Its last row is the front of the cell. *)
  let draw_pattern (paint @ local) ~least pattern =
    let rows = Array.length pattern in
    for row = 0 to rows - 1 do
      let line = pattern.(row) in
      for dx = 0 to String.length line - 1 do
        match line.[dx] with
        | '.' -> ()
        | letter ->
          let dy = cell_height - rows + row in
          paint #{ dx; dy; plan = whole; least; opacity = #1.; color = ink letter }
      done
    done
  ;;

  let draw_daylight (paint @ local) =
    for dy = 0 to cell_height - 1 do
      for dx = 0 to cell_width - 1 do
        let color = sunlight () in
        paint #{ dx; dy; plan = whole; least = 100; opacity = #0.5; color }
      done
    done
  ;;

  (* Stripes, so that nobody takes it for the light of the day. *)
  let draw_fuse_light (paint @ local) =
    for dy = 0 to cell_height - 1 do
      for dx = 0 to cell_width - 1 do
        let opacity = if ((dx / 2) + dy) mod 3 = 0 then #0.75 else #0.3 in
        paint #{ dx; dy; plan = whole; least = 0; opacity; color = burning () }
      done
    done
  ;;

  let draw_flare_light (paint @ local) =
    for dy = 0 to cell_height - 1 do
      for dx = 0 to cell_width - 1 do
        paint #{ dx; dy; plan = whole; least = 0; opacity = #0.6; color = blinding () }
      done
    done
  ;;

  let draw_tracks (paint @ local) ~freshness =
    let foot x y =
      for dy = y to y + 1 do
        for dx = x to x + 1 do
          let opacity = Unboxed.float (0.25 +. (0.23 *. float freshness)) in
          paint #{ dx; dy; plan = whole; least = 100; opacity; color = bloody () }
        done
      done
    in
    foot 2 0;
    foot 8 1 [@nontail]
  ;;

  (* A machine with lamps at the top, where someone in front of it doesn't hide them. *)
  let draw_generator (paint @ local) ~lamps =
    let works = Sides.works lamps
    and rows = Array.length generator in
    for row = 0 to rows - 1 do
      for dx = 0 to cell_width - 1 do
        (* Those of the sides are where the sides are, from above. *)
        let lamp : Sides.side option =
          match (row, dx) with
          | 0, (0 | 1 | 2) -> Some Left
          | 0, (5 | 6) -> Some Up
          | 0, (9 | 10 | 11) -> Some Right
          | 2, (4 | 5 | 6 | 7) -> Some Down
          | _ -> None
        in
        let lamp = Option.fold lamp ~none:Sides.No_lamp ~some:(Sides.get lamps) in
        let color =
          match lamp with
          | Lit -> lamp_on ()
          | Dark -> lamp_dark ()
          | No_lamp when row = 0 -> lamp_off ()
          | No_lamp -> (
            let color = ink generator.(row).[dx] in
            if works && row < rows - 1
            then Light.mix color (lamp_on ()) ~amount:0.4
            else color)
        in
        let dy = cell_height - rows + row in
        paint #{ dx; dy; plan = whole; least = 50; opacity = #1.; color }
      done
    done
  ;;

  let draw_shelf { known; _ } ~x ~y (paint @ local) =
    let left = is_solid (Cells.get known ~x:(x - 1) ~y)
    and right = is_solid (Cells.get known ~x:(x + 1) ~y)
    and has_wall_behind = Cells.get known ~x ~y:(y - 1) = Some Scene.Wall in
    let rack, first, last_row =
      if left || right
      then (
        let wide = String.length shelf_from_the_side.(0) in
        (shelf_from_the_side, (if left then 0 else cell_width - wide), cell_height - 1))
      else ((if has_wall_behind then shelf_behind else low_shelf_behind), 0, 0)
    in
    draw_pattern
      (fun #{ dx; dy; plan; least; opacity; color } ->
        paint #{ dx = first + dx; dy = dy - (cell_height - 1) + last_row; plan; least; opacity; color })
      ~least:55
      rack [@nontail]
  ;;

  (* Over what was in the jars. *)
  let draw_barricade (paint @ local) ~planks =
    for dy = 0 to cell_height - 1 do
      for dx = 0 to cell_width - 1 do
        let color = Light.scale 0.7 (spilled ()) in
        paint #{ dx; dy; plan = whole; least = 75; opacity = #0.8; color }
      done
    done;
    draw_pattern paint ~least:75 fallen_shelf.(planks - 1)
  ;;

  let draw_exit { known; _ } ~x ~y (paint @ local) ~leads_out =
    let is_low = is_open (Cells.get known ~x ~y:(y - 1)) in
    match (leads_out, is_low) with
    | true, true -> draw_pattern paint ~least:100 low_open_door
    | true, false -> draw_pattern paint ~least:100 open_door
    | false, true -> draw_pattern paint ~least:80 low_closed_door
    | false, false -> draw_pattern paint ~least:80 closed_door
  ;;

  let draw_low lab ground ~x ~y (paint @ local) =
    match (ground : Scene.ground) with
    | Wall | Glass | Exit_closed | Exit_open -> ()
    | Floor | Generator _ | Shelf | Barricade _ | Stairs_up -> draw_floor lab ~x ~y paint
    | Tracks { freshness } ->
      draw_floor lab ~x ~y paint;
      draw_tracks paint ~freshness
    | Daylight ->
      draw_floor lab ~x ~y paint;
      draw_daylight paint
    | Fuse_light ->
      draw_floor lab ~x ~y paint;
      draw_fuse_light paint
    | Flare_light ->
      draw_floor lab ~x ~y paint;
      draw_flare_light paint
    | Stairs_down ->
      draw_floor lab ~x ~y paint;
      draw_pattern paint ~least:75 stairs_down
  ;;

  let draw_high lab ground ~x ~y (paint @ local) =
    match (ground : Scene.ground) with
    | Wall -> draw_wall lab ~x ~y ~is_glass:false paint
    | Glass -> draw_wall lab ~x ~y ~is_glass:true paint
    | Stairs_up -> draw_pattern paint ~least:75 stairs_up
    | Generator { lamps } -> draw_generator paint ~lamps
    | Shelf -> draw_shelf lab ~x ~y paint
    | Exit_closed -> draw_exit lab ~x ~y paint ~leads_out:false
    | Exit_open -> draw_exit lab ~x ~y paint ~leads_out:true
    | Barricade { planks } -> draw_barricade paint ~planks
    | Floor | Stairs_down | Daylight | Fuse_light | Flare_light | Tracks _ -> ()
  ;;
end :
sig
  (** On their own, for who draws them over the ground. *)
  val draw_tracks : paint @ local -> freshness:int -> unit

  val draw_fuse_light : paint @ local -> unit
  val draw_flare_light : paint @ local -> unit

  (** The ground, which hides nothing. *)
  val draw_low : lab -> Scene.ground -> x:int -> y:int -> paint @ local -> unit

  (** What stands on it. *)
  val draw_high : lab -> Scene.ground -> x:int -> y:int -> paint @ local -> unit
end)
