(** Draws a scene in 2.5D: seen from above and a little from the front, so that walls
    have a height. A terminal cell shows two pixels, one above the other. *)

(** How many seconds what glows on the edges of the screen takes to come or go. *)
let glow_fades = 0.45

open struct
  (* The ground of a cell, in pixels. *)
  let cell_width = 6
  let cell_height = 4

  (* As high as a cell is deep: what a wall hides is exactly the cell behind it. *)
  let wall_height = cell_height

  (* The height of a wall that would otherwise hide something the player sees. *)
  let low_wall_height = 1

  (* Colours are computed as floats, from 0 to 255 when they can be shown. *)
  type light =
    { r : float;
      g : float;
      b : float
    }

  let light ({ r; g; b } : Theme.color) = { r = float r; g = float g; b = float b }
  let rgb r g b = light { r; g; b }
  let scale k { r; g; b } = { r = r *. k; g = g *. k; b = b *. k }

  let mix a b ~amount =
    let channel a b = a +. ((b -. a) *. amount) in
    { r = channel a.r b.r; g = channel a.g b.g; b = channel a.b b.b }
  ;;

  let unseen = rgb 6 7 11
  let memory_color = rgb 6 9 20
  let black = rgb 0 0 0
  let glass = rgb 120 190 230
  let glass_frame = rgb 206 226 238
  let gold = rgb 250 206 70
  let blood = rgb 200 16 24
  let metal = rgb 128 158 206
  let lamp_on = rgb 255 214 96
  let lamp_off = rgb 34 32 42
  let daylight = rgb 236 248 255
  let sunlight = rgb 255 232 150
  let wood = rgb 206 134 62
  let bloody = rgb 226 44 44

  (* One letter per pixel. A dot is transparent, ['t'] is the shirt. *)
  let human = [ ".hh."; ".ss."; "tttt"; "sTTs"; ".bb."; ".bb." ]
  let zombie = [ ".dd."; ".gy."; "gttg"; "gTTg"; ".kk."; ".k.k" ]
  let stairs_up = [ "..uu.."; ".uuuu."; "uu..uu"; "u....u" ]

  (* A little higher than its cell, to show above the head of who repairs it. *)
  let generator_height = 6

  (* A bookcase, as high. *)
  let shelf = [ "wwwwww"; "wrcyrw"; "wrcyrw"; "wwwwww"; "wycrcw"; "wycrcw" ]

  (* Doors as high as the walls, with a no entry sign or the light of the day behind. *)
  let closed_door =
    [ "mmmmmm"; "mRRRRm"; "mWWWWm"; "mRRRRm"; "miiiim"; "miiikm"; "miiiim"; "miiiim" ]
  ;;

  let open_door =
    [ "GGGGGG"; "GLLLLG"; "GLLLLG"; "GLLLLG"; "GLLLLG"; "GLLLLG"; "GllllG"; "GllllG" ]
  ;;

  (* What shows of them when they would hide something, or someone. *)
  let low_closed_door = [ "RRRRRR"; "RWWWWR"; "RWWWWR"; "RRRRRR" ]
  let low_open_door = [ "GGGGGG"; "GLLLLG"; "GLLLLG"; "GllllG" ]
  let stairs_down = [ "v....v"; "vv..vv"; ".vvvv."; "..vv.." ]

  let ink ~shirt = function
    | 't' -> Some shirt
    | 'T' -> Some (scale 0.8 shirt)
    | 'h' -> Some (rgb 70 44 30)
    | 's' -> Some (rgb 238 190 150)
    | 'b' -> Some (rgb 48 62 110)
    | 'd' -> Some (rgb 44 74 38)
    | 'g' -> Some (rgb 126 200 84)
    | 'y' -> Some (rgb 255 226 90)
    | 'k' -> Some (rgb 70 66 50)
    | 'w' -> Some wood
    | 'r' -> Some (rgb 196 60 60)
    | 'c' -> Some (rgb 70 160 150)
    | 'u' -> Some (rgb 120 224 234)
    | 'v' -> Some (rgb 226 130 234)
    | 'm' -> Some (rgb 150 156 170)
    | 'i' -> Some (rgb 74 80 96)
    | 'R' -> Some (rgb 230 36 32)
    | 'W' -> Some (rgb 255 244 240)
    | 'G' -> Some (rgb 40 214 104)
    | 'L' -> Some (rgb 236 248 255)
    | 'l' -> Some sunlight
    | _ -> None
  ;;

  let is_solid = function
    | Some (Scene.Wall | Glass) -> true
    | Some (Floor | Stairs_up | Stairs_down | Generator _ | Exit_closed | Exit_open
          | Daylight | Shelf | Barricade _ | Tracks _)
    | None -> false
  ;;

  (* How high are the things that nobody should hide, in pixels from the front of their
     cell. *)
  let height_of_thing = function
    | Some (Scene.Stairs_up | Stairs_down | Barricade _ | Tracks _) -> cell_height
    | Some (Generator _) -> generator_height
    | Some Shelf -> List.length shelf
    | Some (Exit_closed | Exit_open) -> List.length open_door
    | Some (Floor | Daylight | Wall | Glass) | None -> 0
  ;;

  (* How solid people are where one of these is behind them, or under their feet. *)
  let see_through = 0.7

  let is_open = function
    | Some (Scene.Floor | Stairs_up | Stairs_down | Generator _ | Exit_closed | Exit_open
          | Daylight | Shelf | Barricade _ | Tracks _) -> true
    | Some (Wall | Glass) | None -> false
  ;;

  let every_cell f =
    for y = -Scene.reach to Scene.reach do
      for x = -Scene.reach to Scene.reach do
        f ~x ~y
      done
    done
  ;;
end

include (struct
  type t =
    { width : int;
      height : int;
      (* Row by row. *)
      pixels : light array;
      (* Where the cell the player is on now starts. *)
      left : int;
      top : int
    }

  (* Where a character is on the way from one cell to the other, in cells. *)
  let on_the_way ~progress ({ x; y; from_x; from_y; _ } : Scene.character) =
    let along from until = float from +. (float (until - from) *. progress) in
    #(along from_x x, along from_y y)
  ;;

  let pixels_across x = Float.to_int (Float.round (x *. float cell_width))
  let pixels_down y = Float.to_int (Float.round (y *. float cell_height))

  (* The player stays in the middle: what moves is the rest. *)
  let create ~width ~height ~player:#(x, y) =
    { width;
      height;
      pixels = Array.make (width * height) unseen;
      left = ((width - cell_width) / 2) - pixels_across x;
      top = ((height - cell_height + wall_height) / 2) - pixels_down y
    }
  ;;

  (* Pixels are placed from the corner of a cell, and can be outside of it. *)
  let paint ?(opacity = 1.) t ~x ~y ~dx ~dy color =
    let px = t.left + (x * cell_width) + dx
    and py = t.top + (y * cell_height) + dy in
    if px >= 0 && px < t.width && py >= 0 && py < t.height
    then (
      let i = (py * t.width) + px in
      t.pixels.(i) <- mix t.pixels.(i) color ~amount:opacity)
  ;;

  let paint_pattern ?opacity t ~x ~y ~dx ~dy ~shirt ~brightness pattern =
    List.iteri
      (fun row line ->
        String.iteri
          (fun column letter ->
            match ink ~shirt letter with
            | None -> ()
            | Some color ->
              let color = scale brightness color in
              paint ?opacity t ~x ~y ~dx:(dx + column) ~dy:(dy + row) color)
          line)
      pattern
  ;;

  (* The player carries a lamp. Zombies, generators that work and open exits glow. *)
  let lighting scene ~progress ~player:#(player_x, player_y) =
    let zombies =
      List.filter_map
        (fun (character : Scene.character) ->
          match character.role with
          | Human -> None
          | Zombie ->
            let #(x, y) = on_the_way ~progress character in
            Some (x, y))
        (Scene.characters scene)
    in
    let lamps = ref [] in
    every_cell (fun ~x ~y ->
      match Scene.ground scene ~x ~y with
      | Some (Generator { lamps = lit }) when lit = View.lamps ->
        lamps := (float x, float y, lamp_on, 0.3) :: !lamps
      | Some Exit_open -> lamps := (float x, float y, daylight, 0.15) :: !lamps
      | _ -> ());
    let lamps = !lamps in
    let brightness x y =
      let distance = Float.hypot (x -. player_x) (y -. player_y) in
      Float.max 0.4 (1.12 /. (1. +. Float.pow (distance /. 5.4) 2.6))
    in
    let shine ~x ~y ~dx ~dy { r; g; b } =
      let x = float x +. ((float dx +. 0.5) /. float cell_width) -. 0.5
      and y = float y +. ((float dy +. 0.5) /. float cell_height) -. 0.5 in
      let k = brightness x y in
      let lit = { r = r *. k *. 1.06; g = g *. k; b = b *. k *. 0.88 } in
      (* Only the strongest lamp counts: together they would hide everything. *)
      let color, amount =
        List.fold_left
          (fun (best, most) (from_x, from_y, color, strength) ->
            let amount = strength -. (0.09 *. Float.hypot (x -. from_x) (y -. from_y)) in
            if amount > most then (color, amount) else (best, most))
          (black, 0.)
          lamps
      in
      (* What is dark by itself stays darker. *)
      let lit = mix lit (scale (0.3 +. (0.7 *. k)) color) ~amount in
      let green = { r = 20. +. (50. *. k); g = 20. +. (190. *. k); b = 50. *. k } in
      List.fold_left
        (fun color (zx, zy) ->
          let amount = 0.3 -. (0.13 *. Float.hypot (x -. zx) (y -. zy)) in
          if amount > 0. then mix color green ~amount else color)
        lit
        zombies
    in
    #(brightness, shine)
  ;;

  let smooth k = k *. k *. (3. -. (2. *. k))

  (* From 0 to 1, as [k] goes from [low] to [high]. *)
  let rise k ~low ~high = smooth (Float.max 0. (Float.min 1. ((k -. low) /. (high -. low))))

  (* Something between 0 and 1 for any place, that changes little by little around it. *)
  let noise x y z =
    let at_corner x y z =
      let h = (x * 374_761_393) + (y * 668_265_263) + (z * 1_440_662_683) in
      let h = (h lxor ((h land 0xffff_ffff) lsr 13)) * 1_274_126_177 in
      float ((h lxor (h lsr 16)) land 0xffff) /. 65_535.
    in
    let x0 = Float.floor x
    and y0 = Float.floor y
    and z0 = Float.floor z in
    let kx = smooth (x -. x0)
    and ky = smooth (y -. y0)
    and kz = smooth (z -. z0) in
    let x = Float.to_int x0
    and y = Float.to_int y0
    and z = Float.to_int z0 in
    let between a b k = a +. ((b -. a) *. k) in
    let along y z = between (at_corner x y z) (at_corner (x + 1) y z) kx in
    let across z = between (along y z) (along (y + 1) z) ky in
    between (across z) (across (z + 1)) kz
  ;;

  (* The same with some smaller details. *)
  let cloud x y z =
    (0.75 *. noise x y z) +. (0.25 *. noise (2.1 *. x) (2.1 *. y) (1.7 *. z))
  ;;

  (* What a zombie smells drifts in like smoke from a sixth of the edges of the screen, the
     one it comes from. [time] is in seconds. *)
  let draw_scent t ~time ~strength arc =
    let middle =
      match (arc : View.arc) with
      | Right -> 0.
      | Down_right -> 60.
      | Down_left -> 120.
      | Left -> 180.
      | Up_left -> 240.
      | Up_right -> 300.
    in
    Array.iteri
      (fun i color ->
        (* From the middle, twice the distance. *)
        let x = float ((2 * (i mod t.width)) + 1 - t.width)
        and y = float ((2 * (i / t.width)) + 1 - t.height) in
        let from_middle = Float.hypot (x /. float t.width) (y /. float t.height) in
        let turn = (Float.atan2 y x *. 180. /. Float.pi) -. middle in
        let turn = turn -. (360. *. Float.round (turn /. 360.)) in
        if strength > 0. && from_middle > 0.6 && Float.abs turn < 45.
        then (
          (* It goes to the middle, and curls on its way. *)
          let along = turn /. 20.
          and inwards = (from_middle *. 3.2) +. (0.7 *. time) in
          let curl = cloud along inwards (0.5 *. time) -. 0.5 in
          let thick = cloud (along +. (0.9 *. curl) +. 40.) (inwards +. (0.6 *. curl)) (0.35 *. time) in
          let sideways = 1. -. rise (Float.abs (turn +. (18. *. curl))) ~low:0. ~high:40.
          and near_edge = rise (from_middle +. (0.35 *. (thick -. 0.5))) ~low:0.62 ~high:1.15 in
          let amount = strength *. sideways *. near_edge *. (0.7 +. (0.6 *. thick)) in
          if amount > 0.004
          then t.pixels.(i) <- mix color blood ~amount:(Float.min 0.95 amount)))
      t.pixels
  ;;

  (* It takes some time to come and go. *)
  let draw_scents t scene ~age ~time =
    let come = rise age ~low:0. ~high:glow_fades in
    let draw = draw_scent t ~time in
    match (Scene.scent_before scene, Scene.scent scene) with
    | Some before, Some now when before = now -> draw ~strength:1. now
    | before, now ->
      Option.iter (draw ~strength:(1. -. come)) before;
      Option.iter (draw ~strength:come) now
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

  (* The edges of the screen are red when zombies are near, and close in at each beat. *)
  let draw_heartbeat t scene ~age ~time =
    let come = rise age ~low:0. ~high:glow_fades in
    let before = Scene.danger_before scene
    and now = (Scene.status scene).danger in
    let between f = f before +. ((f now -. f before) *. come) in
    let strength =
      between (fun danger ->
        float danger /. float View.max_danger *. (0.4 +. (0.45 *. beat ~time danger)))
    and squeeze =
      between (fun danger -> if danger = 0 then 0. else 0.07 *. beat ~time danger)
    in
    if strength > 0.
    then
      Array.iteri
        (fun i color ->
          let x = (float ((2 * (i mod t.width)) + 1) /. float t.width) -. 1.
          and y = (float ((2 * (i / t.width)) + 1) /. float t.height) -. 1. in
          let from_middle = Float.hypot x y in
          if from_middle > 0.5
          then (
            let thick = cloud ((2.6 *. x) +. 9.) ((2.6 *. y) +. 9.) (0.6 *. time) in
            let near_edge =
              rise
                (from_middle +. squeeze +. (0.3 *. (thick -. 0.5)))
                ~low:0.8
                ~high:1.4
            in
            let amount = strength *. near_edge *. (0.75 +. (0.5 *. thick)) in
            if amount > 0.004 then t.pixels.(i) <- mix color blood ~amount))
        t.pixels
  ;;

  (* How to draw the things of a cell: first the ground, which hides nothing, then what
     stands on it. The shape of walls depends on what is [known] to be around, seen or not:
     it must not change with the light. [opacity] is for a whole cell. *)
  let scenery t ~(theme : Theme.t) ~(ground : x:int -> y:int -> Scene.ground option) ~known ~opacity:opacity_of ~brightness ~shine =
    let paint ?(opacity = 1.) t ~x ~y =
      paint ~opacity:(opacity *. opacity_of ~x ~y) t ~x ~y
    and paint_pattern t ~x ~y = paint_pattern ~opacity:(opacity_of ~x ~y) t ~x ~y in
    let ground_color = light theme.ground
    and top_color = light theme.wall_top
    and face_color = light theme.wall_face in
    let solid ~x ~y = is_solid (known ~x ~y) in
    let across f ~from_dy ~to_dy =
      for dy = from_dy to to_dy do
        for dx = 0 to cell_width - 1 do
          f ~dx ~dy
        done
      done
    in
    let draw_ground ~x ~y =
      let wall_behind = solid ~x ~y:(y - 1)
      and wall_on_the_left = solid ~x:(x - 1) ~y in
      across ~from_dy:0 ~to_dy:(cell_height - 1) (fun ~dx ~dy ->
        let is_joint = dx = cell_width - 1 || dy = cell_height - 1 in
        let shade = if is_joint then 0.84 else 1.04 in
        let shade = if wall_behind then shade *. (0.6 +. (0.12 *. float dy)) else shade in
        let shade =
          if wall_on_the_left then shade *. Float.min 1. (0.7 +. (0.1 *. float dx)) else shade
        in
        paint t ~x ~y ~dx ~dy (shine ~x ~y ~dx ~dy (scale shade ground_color)))
    in
    let draw_stairs ~x ~y pattern =
      across ~from_dy:0 ~to_dy:(cell_height - 1) (fun ~dx ~dy ->
        paint t ~x ~y ~dx ~dy ~opacity:0.55 black);
      let brightness = Float.max 0.55 (brightness (float x) (float y)) in
      paint_pattern t ~x ~y ~dx:0 ~dy:0 ~shirt:black ~brightness pattern
    in
    (* A machine with lamps at the top, where someone in front of it doesn't hide them. *)
    let draw_generator ~x ~y ~lamps =
      let works = lamps = View.lamps in
      let brightness = Float.max 0.5 (brightness (float x) (float y)) in
      let body = if works then mix metal lamp_on ~amount:0.4 else metal in
      let top = cell_height - generator_height in
      across ~from_dy:top ~to_dy:(cell_height - 1) (fun ~dx ~dy ->
        let is_side = dx = 0 || dx = cell_width - 1 in
        let color =
          match dy - top with
          | 0 -> if dx < lamps then lamp_on else lamp_off
          | 1 | 3 -> scale (if is_side then 0.8 else 1.) body
          (* An engine behind a grid. *)
          | 2 | 4 ->
            if is_side then scale 0.8 body else if dx mod 2 = 1 then lamp_off else body
          | _ -> scale 0.45 body
        in
        paint t ~x ~y ~dx ~dy (scale brightness color))
    in
    (* Against the side, as one can walk past it. *)
    let draw_shelf ~x ~y =
      let brightness = Float.max 0.55 (brightness (float x) (float y)) in
      paint_pattern t ~x ~y ~dx:0 ~dy:(cell_height - List.length shelf) ~shirt:black
        ~brightness shelf
    in
    (* One row for each plank that is left, over what fell. *)
    let draw_barricade ~x ~y ~planks =
      let brightness = Float.max 0.55 (brightness (float x) (float y)) in
      across ~from_dy:0 ~to_dy:(cell_height - 1) (fun ~dx ~dy ->
        paint t ~x ~y ~dx ~dy ~opacity:0.6 black;
        if dy < planks
        then (
          let shade = if (dx + dy) mod 3 = 0 then 0.6 else 1. in
          paint t ~x ~y ~dx ~dy (scale (shade *. brightness) wood)))
    in
    let draw_exit ~x ~y ~leads_out =
      let is_low = is_open (known ~x ~y:(y - 1)) in
      let pattern =
        match (leads_out, is_low) with
        | true, true -> low_open_door
        | true, false -> open_door
        | false, true -> low_closed_door
        | false, false -> closed_door
      in
      let brightness =
        if leads_out then 1. else Float.max 0.8 (brightness (float x) (float y))
      in
      paint_pattern t ~x ~y ~dx:0 ~dy:(cell_height - List.length pattern) ~shirt:black
        ~brightness pattern
    in
    let draw_wall ~x ~y =
      let height = if is_open (known ~x ~y:(y - 1)) then low_wall_height else wall_height in
      across ~from_dy:(-height) ~to_dy:(cell_height - 1 - height) (fun ~dx ~dy ->
        let is_edge =
          (dy = -height && not (solid ~x ~y:(y - 1)))
          || (dx = 0 && not (solid ~x:(x - 1) ~y))
        in
        let shade = if is_edge then 1.2 else 1. in
        paint t ~x ~y ~dx ~dy (shine ~x ~y ~dx ~dy (scale shade top_color)));
      (* The face of a wall is hidden if there is another one in front. *)
      across ~from_dy:(cell_height - height) ~to_dy:(cell_height - 1) (fun ~dx ~dy ->
        let row = dy - (cell_height - height) in
        let is_mortar = row = 2 || dx = if row < 2 then 1 else 4 in
        let shade = (if is_mortar then 0.6 else 0.95) *. (1.1 -. (0.1 *. float row)) in
        paint t ~x ~y ~dx ~dy (shine ~x ~y ~dx ~dy (scale shade face_color)))
    in
    let draw_glass ~x ~y =
      draw_ground ~x ~y;
      let height = wall_height in
      across ~from_dy:(-height) ~to_dy:(cell_height - 1 - height) (fun ~dx ~dy ->
        paint t ~x ~y ~dx ~dy ~opacity:0.28 (shine ~x ~y ~dx ~dy glass));
      across ~from_dy:(cell_height - height) ~to_dy:(cell_height - 1) (fun ~dx ~dy ->
        let is_glint = dx + dy = 4 in
        let color = if is_glint then glass_frame else glass in
        let opacity = if is_glint then 0.6 else 0.4 in
        paint t ~x ~y ~dx ~dy ~opacity (shine ~x ~y ~dx ~dy color))
    in
    (* Two feet, brighter as they are fresh. *)
    let draw_tracks ~x ~y ~freshness =
      let opacity = 0.25 +. (0.23 *. float freshness) in
      List.iter
        (fun (dx, dy) -> paint t ~x ~y ~dx ~dy ~opacity bloody)
        [ (1, 0); (1, 1); (4, 1); (4, 2) ]
    in
    let draw_low ~x ~y =
      match ground ~x ~y with
      | None | Some (Wall | Glass | Exit_closed | Exit_open) -> ()
      | Some (Floor | Generator _ | Shelf | Barricade _) -> draw_ground ~x ~y
      | Some (Tracks { freshness }) ->
        draw_ground ~x ~y;
        draw_tracks ~x ~y ~freshness
      | Some Daylight ->
        draw_ground ~x ~y;
        across ~from_dy:0 ~to_dy:(cell_height - 1) (fun ~dx ~dy ->
          paint t ~x ~y ~dx ~dy ~opacity:0.5 sunlight)
      | Some Stairs_up ->
        draw_ground ~x ~y;
        draw_stairs ~x ~y stairs_up
      | Some Stairs_down ->
        draw_ground ~x ~y;
        draw_stairs ~x ~y stairs_down
    and draw_high ~x ~y =
      match ground ~x ~y with
      | Some Wall -> draw_wall ~x ~y
      | Some Glass -> draw_glass ~x ~y
      | Some (Generator { lamps }) -> draw_generator ~x ~y ~lamps
      | Some Shelf -> draw_shelf ~x ~y
      | Some Exit_closed -> draw_exit ~x ~y ~leads_out:false
      | Some Exit_open -> draw_exit ~x ~y ~leads_out:true
      | Some (Barricade { planks }) -> draw_barricade ~x ~y ~planks
      | Some
          (Floor | Stairs_up | Stairs_down | Daylight | Tracks _)
      | None -> ()
    in
    #(draw_low, draw_high)
  ;;

  (* How much of what the player sees is over what they remember. Light comes and goes with
     the move. *)
  let presence scene ~progress ~x ~y =
    match Scene.sight scene ~x ~y with
    | Seen -> 1.
    | Appears -> progress
    | Disappears -> 1. -. progress
    | Unseen -> 0.
  ;;

  (* What the player has seen before, all in the same dim light: it may have changed since. *)
  let draw_memories t scene ~theme ~progress =
    let ground ~x ~y =
      match Scene.sight scene ~x ~y with
      | Appears -> Scene.remembered_before scene ~x ~y
      | Seen | Disappears | Unseen -> Scene.remembered scene ~x ~y
    in
    let brightness _ _ = 0.6
    and shine ~x:_ ~y:_ ~dx:_ ~dy:_ color = scale 0.6 color
    and known = Scene.remembered scene
    and opacity ~x:_ ~y:_ = 1. in
    let #(draw_low, draw_high) =
      scenery t ~theme ~ground ~known ~opacity ~brightness ~shine
    in
    let every_place f =
      for y = -(t.top / cell_height) - 1 to ((t.height - t.top) / cell_height) + 1 do
        for x = -(t.left / cell_width) - 1 to ((t.width - t.left) / cell_width) + 1 do
          if presence scene ~progress ~x ~y < 1. then f ~x ~y
        done
      done
    in
    every_place draw_low;
    every_place draw_high;
    Array.iteri
      (fun i color -> t.pixels.(i) <- mix color memory_color ~amount:0.45)
      t.pixels
  ;;

  let draw ?(progress = 1.) ?(age = glow_fades) ?(time = 0.) scene ~width ~height =
    let #(player_x, player_y) = on_the_way ~progress (Scene.player scene) in
    let player = #(player_x, player_y) in
    let t = create ~width:(Int.max 0 width) ~height:(Int.max 0 height) ~player in
    let theme = Theme.of_floor (Scene.floor scene) in
    draw_memories t scene ~theme ~progress;
    let #(brightness, shine) = lighting scene ~progress ~player in
    let known = Scene.remembered scene
    and opacity = presence scene ~progress in
    let ground ~x ~y =
      match Scene.sight scene ~x ~y with
      | Seen | Appears -> Scene.ground scene ~x ~y
      | Disappears when progress < 1. -> known ~x ~y
      | Disappears | Unseen -> None
    in
    let #(draw_low, draw_high) =
      scenery t ~theme ~ground ~known ~opacity ~brightness ~shine
    in
    (* Pixels from the corner of the cell the player is on. *)
    let is_on_something ~dx ~dy =
      let down i size = if i >= 0 then i / size else ((i + 1) / size) - 1 in
      let x = down dx cell_width
      and y = down dy cell_height in
      let from_front = ((y + 1) * cell_height) - dy in
      height_of_thing (ground ~x ~y) >= from_front
      || height_of_thing (ground ~x ~y:(y + 1)) >= from_front + cell_height
    in
    let draw_character ({ role; x; y; _ } as character : Scene.character) =
      let is_player = x = 0 && y = 0 in
      let #(at_x, at_y) = on_the_way ~progress character in
      let left = pixels_across at_x
      and top = pixels_down at_y in
      let paint ~dx ~dy ~opacity color = paint t ~x:0 ~y:0 ~dx ~dy ~opacity color in
      let pattern, shirt =
        match role with
        | Human -> (human, rgb 214 58 52)
        | Zombie -> (zombie, rgb 104 96 76)
      in
      let feet = 2 in
      for dx = 0 to cell_width - 1 do
        let is_end = dx = 0 || dx = cell_width - 1 in
        if is_player && is_end
        then paint ~dx:(left + dx) ~dy:(top + feet) ~opacity:0.8 gold
        else paint ~dx:(left + dx) ~dy:(top + feet) ~opacity:0.45 black;
        if is_player && not is_end
        then paint ~dx:(left + dx) ~dy:(top + feet + 1) ~opacity:0.8 gold
      done;
      let brightness = Float.max 0.5 (brightness at_x at_y)
      and shirt = if is_player then gold else shirt in
      List.iteri
        (fun row line ->
          String.iteri
            (fun column letter ->
              let dx = left + 1 + column
              and dy = top + feet + 1 - List.length pattern + row in
              let opacity = if is_on_something ~dx ~dy then see_through else 1. in
              Option.iter
                (fun color -> paint ~dx ~dy ~opacity (scale brightness color))
                (ink ~shirt letter))
            line)
        pattern
    in
    (* From the back to the front. *)
    every_cell draw_low;
    let characters = Array.make ((2 * Scene.reach) + 1) [] in
    List.iter
      (fun (character : Scene.character) ->
        (* Between two rows, they are in front of what is in the first. *)
        let row = Int.min Scene.reach (Int.max character.y character.from_y) in
        characters.(row + Scene.reach) <- character :: characters.(row + Scene.reach))
      (Scene.characters scene);
    for y = -Scene.reach to Scene.reach do
      for x = -Scene.reach to Scene.reach do
        draw_high ~x ~y
      done;
      List.iter draw_character characters.(y + Scene.reach)
    done;
    draw_heartbeat t scene ~age ~time;
    draw_scents t scene ~age ~time;
    t
  ;;

  let width t = t.width
  let height t = t.height

  let pixel t ~x ~y : Theme.color =
    let { r; g; b } = t.pixels.((y * t.width) + x) in
    (* In steps, so that neighbours are often the same and take less to send. *)
    let channel c = Int.max 0 (Int.min 255 (4 * Float.to_int (Float.round (c /. 4.)))) in
    { r = channel r; g = channel g; b = channel b }
  ;;

  let shows t scene =
    let all = ref true in
    every_cell (fun ~x ~y ->
      match Scene.ground scene ~x ~y with
      | None | Some (Wall | Glass) -> ()
      | Some _ ->
        let left = t.left + (x * cell_width)
        and top = t.top + (y * cell_height) in
        (* Without the joint below it, a cell is still whole. *)
        let bottom = top + cell_height - 1 in
        if left < 0 || top < 0 || left + cell_width > t.width || bottom > t.height
        then all := false);
    !all
  ;;
end :
sig
  type t

  (** The player is in the middle. What doesn't fit is left out. [progress] goes from 0,
      when everyone is still where they come from and sees what they did there, to 1.

      Scents and heartbeats move for as long as they are there: [age] is for how many seconds the scene has
      been shown, and [time] is in seconds as well, from anywhere. *)
  val draw
    :  ?progress:float
    -> ?age:float
    -> ?time:float
    -> Scene.t
    -> width:int
    -> height:int
    -> t

  (** Whether all that the scene has fits in the picture, except for the furthest walls. *)
  val shows : t -> Scene.t -> bool

  val width : t -> int
  val height : t -> int
  val pixel : t -> x:int -> y:int -> Theme.color
end)

(** One line of text for two lines of pixels. *)
let to_image t =
  let open Notty in
  let color ({ r; g; b } : Theme.color) = A.rgb_888 ~r ~g ~b in
  let upper_half = Uchar.of_int 0x2580 in
  let row y =
    let cell x = (pixel t ~x ~y:(2 * y), pixel t ~x ~y:((2 * y) + 1)) in
    (* Neighbours that look the same share one escape sequence. *)
    let rec runs x acc =
      if x >= width t
      then I.hcat (List.rev acc)
      else (
        let ((upper, lower) as first) = cell x in
        let rec until x' = if x' < width t && cell x' = first then until (x' + 1) else x' in
        let next = until (x + 1) in
        let image =
          if upper = lower
          then I.char A.(bg (color upper)) ' ' (next - x) 1
          else I.uchar A.(fg (color upper) ++ bg (color lower)) upper_half (next - x) 1
        in
        runs next (image :: acc))
    in
    runs 0 []
  in
  I.vcat (List.init (height t / 2) row)
;;
