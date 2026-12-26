(** Draws a scene in 2.5D: seen from above and a little from the front, so that walls
    have a height. What is made of many cells, such as walls, floors or a row of racks, is
    drawn as one thing: the shape of a cell depends on those around it. *)

open struct
  let cell_width = Cells.width
  let cell_height = Cells.height

  (* As high as a cell is deep: what a wall hides is exactly the cell behind it. *)
  let wall_height = cell_height

  (* The height of a wall that would otherwise hide something the player sees. *)
  let low_wall_height = 1
  let[@inline] light ({ r; g; b } : Theme.color) = Light.rgb r g b
  let unseen () = Light.rgb 4 7 10
  let black () = Light.rgb 0 0 0
  let glass () = Light.rgb 96 176 236
  let glass_frame () = Light.rgb 206 226 238
  let gold () = Light.rgb 250 206 70
  let steel () = Light.rgb 60 124 154
  let lamp_on () = Light.rgb 255 214 96
  let lamp_off () = Light.rgb 34 32 42
  let sunlight () = Light.rgb 255 232 150
  let spilled () = Light.rgb 60 200 120
  let bloody () = Light.rgb 236 36 40
  let dried_blood () = Light.rgb 104 8 14
  let human_shirt () = Light.rgb 58 112 214
  let zombie_shirt () = Light.rgb 196 206 200

  (* One letter per pixel, which is twice as high as wide. A dot is transparent, and ['t'] is
     for a shirt. As a character of the terminal has only two colours, they look best when no
     four pixels that are in the same one have more. Zombies raise their arms. *)
  let human = [| "..hhhh.."; "..ssss.."; ".tttttt."; "tttTTttt"; "..bbbb.."; "..b..b.." |]
  let zombie = [| "..gggg.."; "g.egge.g"; "g.gggg.g"; "ttqqqqtt"; ".tqqqqt."; "..d..d.." |]
  let stairs_up = [| "....uuuu...."; "..uuuuuuuu.."; ".uuu....uuu."; "uu........uu" |]
  let stairs_down = [| "vv........vv"; ".vvv....vvv."; "..vvvvvvvv.."; "....vvvv...." |]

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

  (* A rack of jars, as high. *)
  let shelf =
    [| "wwwwwwwwwwww";
       "wojJocCojJow";
       "wojJocCojJow";
       "wwwwwwwwwwww";
       "wocCojJocCow";
       "wocCojJocCow"
    |]
  ;;

  (* Doors as high as the walls, with a no entry sign or the light of the day behind. *)
  let closed_door =
    [| "mmmmmmmmmmmm";
       "mmRRRRRRRRmm";
       "mRWWWWWWWWRm";
       "mmRRRRRRRRmm";
       "miiiiiiiiiim";
       "miiiiiiiikkm";
       "miiiiiiiiiim";
       "miiiiiiiiiim"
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
  let low_closed_door = [| "mmRRRRRRRRmm"; "mRWWWWWWWWRm"; "mRWWWWWWWWRm"; "mmRRRRRRRRmm" |]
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
    | 'u' -> Light.rgb 130 236 244
    | 'v' -> Light.rgb 255 178 84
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

  let is_solid = function
    | Some (Scene.Wall | Glass) -> true
    | Some (Floor | Stairs_up | Stairs_down | Generator _ | Exit_closed | Exit_open
          | Daylight | Shelf | Barricade _ | Tracks _)
    | None -> false
  ;;

  let is_open = function
    | Some (Scene.Floor | Stairs_up | Stairs_down | Generator _ | Exit_closed | Exit_open
          | Daylight | Shelf | Barricade _ | Tracks _) -> true
    | Some (Wall | Glass) | None -> false
  ;;

  let is_exit = function
    | Some (Scene.Exit_closed | Exit_open) -> true
    | Some (Floor | Stairs_up | Stairs_down | Generator _ | Daylight | Shelf | Barricade _
          | Tracks _ | Wall | Glass)
    | None -> false
  ;;

  let is_wall = function
    | Some Scene.Wall -> true
    | Some (Floor | Stairs_up | Stairs_down | Generator _ | Daylight | Shelf | Barricade _
          | Tracks _ | Exit_closed | Exit_open | Glass)
    | None -> false
  ;;

  (* How high are the things that nobody should hide, in pixels from the front of their
     cell. *)
  let height_of_thing = function
    | Some (Scene.Stairs_up | Stairs_down | Barricade _ | Tracks _) -> cell_height
    | Some (Generator _) -> Array.length generator
    | Some Shelf -> Array.length shelf
    | Some (Exit_closed | Exit_open) -> Array.length open_door
    | Some (Floor | Daylight | Wall | Glass) | None -> 0
  ;;

  (* How solid people are where one of these is behind them, or under their feet. *)
  let see_through = 0.6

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

include (struct
  type t =
    { canvas : Canvas.t;
      lighting : Lighting.t;
      (* How many columns of characters, and rows of pixels. *)
      mutable columns : int;
      mutable height : int;
      (* Where the cell the player is on now starts, in pixels. *)
      mutable left : int;
      mutable top : int;
      (* What the player knows of each place that shows, and what is drawn there now: first
         what they remember, then what they see. *)
      known : Scene.ground option Cells.t;
      ground : Scene.ground option Cells.t;
      (* How much of what the player sees is over what they remember, and how much of what
         they remember is over the dark, in thousandths. *)
      presence : int Cells.t;
      memory : int Cells.t
    }

  let create () =
    { canvas = Canvas.create ();
      lighting = Lighting.create ();
      columns = 0;
      height = 0;
      left = 0;
      top = 0;
      known = Cells.create ~outside:None;
      ground = Cells.create ~outside:None;
      presence = Cells.create ~outside:0;
      memory = Cells.create ~outside:0
    }
  ;;

  (* What is being drawn. *)
  type layer =
    | Memories
    | Sight

  (* Where a character is on the way from one cell to the other, in cells. *)
  let on_the_way ~progress ({ x; y; from_x; from_y; _ } : Scene.character) =
    let along from until = float from +. (float (until - from) *. progress) in
    #(along from_x x, along from_y y)
  ;;

  let pixels_across x = Float.to_int (Float.round (x *. float cell_width))
  let pixels_down y = Float.to_int (Float.round (y *. float cell_height))

  (* The player stays in the middle: what moves is the rest. *)
  let start t ~columns ~height ~player:#(x, y) =
    let columns = Int.max 0 columns
    and height = Int.max 0 height in
    Canvas.clear t.canvas ~columns ~height (unseen ());
    t.columns <- columns;
    t.height <- height;
    t.left <- (2 * ((columns - (cell_width / 2)) / 2)) - pixels_across x;
    (* When nobody moves, characters of the terminal start where cells do. *)
    t.top <- (2 * ((height - cell_height + wall_height) / 4)) - pixels_down y
  ;;

  (* All the cells that show, and those next to them. *)
  let look t cells f =
    let margin = 2 in
    Cells.fill
      cells
      ~left:(-(t.left / cell_width) - margin)
      ~top:(-(t.top / cell_height) - margin)
      ~right:((((2 * t.columns) - t.left) / cell_width) + margin)
      ~bottom:(((t.height - t.top) / cell_height) + margin)
      f
  ;;

  (* Pixels are placed from the corner of a cell, and can be outside of it. *)
  let[@inline] paint t ~x ~y ~dx ~dy ~opacity color =
    Canvas.paint
      t.canvas
      ~x:(t.left + (x * cell_width) + dx)
      ~y:(t.top + (y * cell_height) + dy)
      ~opacity
      color [@nontail]
  ;;

  (* What the player has seen before is all in the same dim light, without much colour: it may
     have changed since. *)
  let[@inline] shine t layer ~x ~y ~dx ~dy color =
    match layer with
    | Sight ->
      Lighting.shine t.lighting ~x:((x * cell_width) + dx) ~y:((y * cell_height) + dy) color
    | Memories ->
      Light.mix
        (Light.scale 0.23 (Light.mix color (Light.grey color) ~amount:0.35))
        (Light.rgb 6 12 18)
        ~amount:0.2
  ;;

  (* The same light for a whole thing, for it to stay easy to recognise. *)
  let brightness t layer ~x ~y ~least =
    match layer with
    | Sight ->
      Float.max
        least
        (Lighting.brightness
           t.lighting
           ~x:((x * cell_width) + (cell_width / 2))
           ~y:((y * cell_height) + (cell_height / 2)))
    | Memories -> 0.3
  ;;

  (* What the player sees fades into what they remember, and that into the dark, instead of
     stopping at the side of a cell. For each cell, this is how much of it shows at its
     middle, in the middle of its sides and in its corners. *)
  module Fade = struct
    type t =
      { whole : bool;
        middle : int;
        left : int;
        right : int;
        up : int;
        down : int;
        up_left : int;
        up_right : int;
        down_left : int;
        down_right : int
      }

    let most = 1000

    let share t layer ~solid ~x ~y =
      match layer with
      | Memories -> Cells.get t.memory ~x ~y
      | Sight ->
        (match Cells.get t.known ~x ~y with
         | None -> 0
         (* What is seen of a room must not depend on which of its walls are. *)
         | Some (Wall | Glass) when not solid -> most
         | Some _ -> Cells.get t.presence ~x ~y)
    ;;

    let of_cell t layer ~x ~y = exclave_
      let solid = is_solid (Cells.get t.known ~x ~y) in
      let at dx dy = share t layer ~solid ~x:(x + dx) ~y:(y + dy) in
      let middle =
        match layer with
        | Memories -> Cells.get t.memory ~x ~y
        | Sight -> Cells.get t.presence ~x ~y
      in
      let left = at (-1) 0
      and right = at 1 0
      and up = at 0 (-1)
      and down = at 0 1
      and up_left = at (-1) (-1)
      and up_right = at 1 (-1)
      and down_left = at (-1) 1
      and down_right = at 1 1 in
      let least =
        Int.min
          (Int.min (Int.min left right) (Int.min up down))
          (Int.min (Int.min up_left up_right) (Int.min down_left down_right))
      in
      stack_
        { whole = Int.min middle least = most;
          middle;
          left;
          right;
          up;
          down;
          up_left;
          up_right;
          down_left;
          down_right
        }
    ;;

    let[@inline] opacity (t @ local) ~dx ~dy =
      if t.whole
      then #1.
      else (
        let dy = Int.max 0 (Int.min (cell_height - 1) dy) in
        let a = ((float dx +. 0.5) /. float cell_width) -. 0.5
        and b = ((float dy +. 0.5) /. float cell_height) -. 0.5 in
        let is_left = a < 0.
        and is_up = b < 0. in
        let side = if is_left then t.left else t.right
        and end_ = if is_up then t.up else t.down
        and corner =
          if is_up
          then if is_left then t.up_left else t.up_right
          else if is_left
          then t.down_left
          else t.down_right
        in
        let a = Float.abs a
        and b = Float.abs b in
        let shown =
          ((1. -. a) *. (1. -. b) *. float t.middle)
          +. (a *. (1. -. b) *. float side)
          +. ((1. -. a) *. b *. float end_)
          +. (a *. b *. float corner)
        in
        Noise.rise shown ~low:300. ~high:900. [@nontail])
    ;;
  end

  let[@inline] paint_faded t fade ~x ~y ~dx ~dy ~plan ~opacity color =
    let shown = Fade.opacity fade ~dx ~dy:plan in
    paint t ~x ~y ~dx ~dy ~opacity:(opacity *. Unboxed.to_float shown) color [@nontail]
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

  let[@inline] cell_of scene ~x ~y =
    let #(x, y) = Scene.place scene ~x ~y in
    Decor.cell ~x ~y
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

  let draw_floor t scene layer (theme : Theme.t) ~x ~y =
    let decor = Scene.decor scene
    and time_gone = Scene.time_gone scene
    and cell = cell_of scene ~x ~y
    and #(at_x, at_y) = Scene.place scene ~x ~y
    and fade = Fade.of_cell t layer ~x ~y in
    let solid dx dy = is_solid (Cells.get t.known ~x:(x + dx) ~y:(y + dy)) in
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
            (most (when_ behind 0.46 (v /. 5.)) (when_ left 0.34 (u /. 5.)))
            (most
               (when_ right 0.2 ((6. -. u) /. 3.))
               (when_ corner 0.4 (Float.sqrt ((u *. u) +. (v *. v)) /. 5.)))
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
          | 1 -> Light.scale 0.62 (Light.mix ground (steel ()) ~amount:0.35)
          | 2 -> Light.scale 0.5 (Light.mix ground (steel ()) ~amount:0.35)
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
        |> shine t layer ~x ~y ~dx ~dy
        |> paint_faded t fade ~x ~y ~dx ~dy ~plan:dy ~opacity:1.
      done
    done
  ;;

  (* A wall that would hide what is behind it is low. *)
  let is_low t ~x ~y =
    is_solid (Cells.get t.known ~x ~y) && is_open (Cells.get t.known ~x ~y:(y - 1))
  ;;

  (* Walls are one shape with round corners: each column of pixels starts and ends where it
     has to. Pipes run along their middle. *)
  let draw_wall t scene layer (theme : Theme.t) ~x ~y =
    let decor = Scene.decor scene
    and time_gone = Scene.time_gone scene
    and cell = cell_of scene ~x ~y
    and #(at_x, _) = Scene.place scene ~x ~y
    and fade = Fade.of_cell t layer ~x ~y in
    let known dx dy = Cells.get t.known ~x:(x + dx) ~y:(y + dy) in
    let solid dx dy = is_solid (known dx dy)
    and wall dx dy = is_wall (known dx dy)
    (* Doors must stay in line with walls. *)
    and free dx dy = is_open (known dx dy) && not (is_exit (known dx dy))
    and bare dx dy = known dx dy = Some Floor in
    let height = if is_open (known 0 (-1)) then low_wall_height else wall_height in
    (* What shows of the front is the same all along a wall, even where another one meets it. *)
    let face =
      if is_low t ~x:(x - 1) ~y || is_low t ~x:(x + 1) ~y then low_wall_height else height
    in
    let block side end_ = solid side 0 && solid 0 end_ && solid side end_ in
    let is_thick = block 1 1 || block (-1) 1 || block 1 (-1) || block (-1) (-1) in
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
    then draw_floor t scene layer theme ~x ~y;
    let wall_behind = solid 0 (-1)
    and wall_on_the_left = solid (-1) 0
    and wall_on_the_right = solid 1 0
    and pipe_left = wall (-1) 0
    and pipe_right = wall 1 0
    and pipe_back = wall 0 (-1)
    and pipe_front = wall 0 1 in
    let filled = if face = low_wall_height then 3. else 5. in
    let[@inline] bends ~radius on_the_left on_the_right dx =
      let from_left = (float dx +. 0.5) /. 2. in
      Int.max
        (if on_the_left then bend ~radius from_left else 0)
        (if on_the_right then bend ~radius (6. -. from_left) else 0)
    in
    let front_at dx =
      cell_height
      - bends ~radius:3. cut_front_left cut_front_right dx
      + bends ~radius:filled fill_front_left fill_front_right dx
    and back_at dx =
      bends ~radius:3. cut_back_left cut_back_right dx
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
          (dy - back + height <= back_step && not wall_behind) || (dx < 2 && not wall_on_the_left)
        and is_far_rim = dx >= cell_width - 2 && not wall_on_the_right
        and is_pipe =
          (not is_thick)
          &&
          if dx = 5 || dx = 6
          then
            row = 1 || (row < 1 && pipe_back) || (row > 1 && pipe_front)
          else row = 1 && if dx < 5 then pipe_left else pipe_right
        in
        let top = light theme.wall_top in
        let color =
          if is_rim
          then Light.scale 1.3 top
          else if is_pipe
          then Light.scale 1.05 (Light.mix top (steel ()) ~amount:0.3)
          else if is_far_rim
          then Light.scale 0.86 top
          else top
        in
        stain decor cell ~time_gone ~bleeds:false ~dx ~dy color
        |> shine t layer ~x ~y ~dx ~dy
        |> paint_faded
             t
             fade
             ~x
             ~y
             ~dx
             ~dy
             ~plan:(row * cell_height / (cell_height + height - face))
             ~opacity:1.
      done;
      if not pipe_front
      then (
        (* Panels are of three cells. Some have a vent. *)
        let place = Noise.wrap ((at_x * cell_width) + dx) around_width in
        let panel = place / slab_width
        and inside = place mod slab_width in
        let has_vent = Unboxed.to_float (Noise.chance panel 7 (Scene.floor scene)) > 0.6 in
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
            | 0 when face = low_wall_height -> Light.scale 0.7 panel
            | _ when row >= 1 && row <= 1 + front_step -> light theme.stripe
            | 3 -> Light.scale 0.5 panel
            | 2 when is_vent -> Light.scale (if inside land 2 = 0 then 0.42 else 0.7) panel
            | _ -> if inside = 0 then Light.scale 0.78 panel else panel
          in
          Light.scale shade color
          |> stain decor cell ~time_gone ~bleeds:true ~dx ~dy
          |> shine t layer ~x ~y ~dx ~dy
          |> paint_faded t fade ~x ~y ~dx ~dy ~plan:dy ~opacity:1.
        done)
    done
  ;;

  (* Panes that touch are a single one, in one frame. *)
  let draw_glass t scene layer theme ~x ~y =
    draw_floor t scene layer theme ~x ~y;
    let fade = Fade.of_cell t layer ~x ~y
    and #(at_x, at_y) = Scene.place scene ~x ~y in
    let solid dx dy = is_solid (Cells.get t.known ~x:(x + dx) ~y:(y + dy)) in
    let left = solid (-1) 0
    and right = solid 1 0
    and behind = solid 0 (-1)
    and in_front = solid 0 1 in
    (* It reflects what light there is, whatever its colour. *)
    let brightness = brightness t layer ~x ~y ~least:0.65 in
    let last = if in_front then -1 else cell_height - 1 in
    for dy = -wall_height to last do
      for dx = 0 to cell_width - 1 do
        let is_frame =
          (dx < 2 && not left)
          || (dx >= cell_width - 2 && not right)
          || (dy = -wall_height && not behind)
          || dy = cell_height - 1
          || (dy = -1 && not in_front)
        in
        let across = (at_x * cell_width) + dx + (2 * ((at_y * cell_height) + dy)) in
        let is_glint =
          dy >= 0
          &&
          match Noise.wrap across 40 with
          | 0 | 1 | 2 | 6 -> true
          | _ -> false
        in
        let color = if is_frame || is_glint then glass_frame () else glass ()
        and opacity =
          if is_frame then 0.55 else if is_glint then 0.6 else if dy < 0 then 0.42 else 0.52
        in
        paint_faded t fade ~x ~y ~dx ~dy ~plan:dy ~opacity (Light.scale brightness color)
      done
    done
  ;;

  (* Its last row is the front of the cell. *)
  let draw_pattern t ~x ~y ~opacity ~brightness pattern =
    let rows = Array.length pattern in
    for row = 0 to rows - 1 do
      let line = pattern.(row) in
      for dx = 0 to String.length line - 1 do
        match line.[dx] with
        | '.' -> ()
        | letter ->
          paint
            t
            ~x
            ~y
            ~dx
            ~dy:(cell_height - rows + row)
            ~opacity
            (Light.scale brightness (ink letter))
      done
    done
  ;;

  let draw_stairs t layer ~x ~y ~opacity pattern =
    for dy = 0 to cell_height - 1 do
      for dx = 0 to cell_width - 1 do
        let is_corner =
          (dy = 0 || dy = cell_height - 1) && (dx = 0 || dx = cell_width - 1)
        in
        if not is_corner then paint t ~x ~y ~dx ~dy ~opacity:(0.55 *. opacity) (black ())
      done
    done;
    draw_pattern t ~x ~y ~opacity ~brightness:(brightness t layer ~x ~y ~least:0.55) pattern
  ;;

  let draw_tracks t ~x ~y ~opacity ~freshness =
    let opacity = opacity *. (0.25 +. (0.23 *. float freshness)) in
    let foot dx dy =
      for i = 0 to 1 do
        paint t ~x ~y ~dx:(dx + i) ~dy ~opacity (bloody ());
        paint t ~x ~y ~dx:(dx + i) ~dy:(dy + 1) ~opacity (bloody ())
      done
    in
    foot 2 0;
    foot 8 1
  ;;

  (* A machine with lamps at the top, where someone in front of it doesn't hide them. *)
  let draw_generator t layer ~x ~y ~opacity ~lamps =
    let brightness = brightness t layer ~x ~y ~least:0.5
    and works = lamps = View.lamps
    and rows = Array.length generator in
    for row = 0 to rows - 1 do
      for dx = 0 to cell_width - 1 do
        let color =
          if row = 0
          then if dx / 2 < lamps then lamp_on () else lamp_off ()
          else (
            let color = ink generator.(row).[dx] in
            if works && row < rows - 1 then Light.mix color (lamp_on ()) ~amount:0.4 else color)
        in
        let dy = cell_height - rows + row in
        paint t ~x ~y ~dx ~dy ~opacity (Light.scale brightness color)
      done
    done
  ;;

  (* Against the side, as one can walk past it. Racks side by side are a single one. *)
  let draw_shelf t layer ~x ~y ~opacity =
    let brightness = brightness t layer ~x ~y ~least:0.55
    and rows = Array.length shelf in
    let is_shelf dx = Cells.get t.known ~x:(x + dx) ~y = Some Scene.Shelf in
    let left = is_shelf (-1)
    and right = is_shelf 1 in
    for row = 0 to rows - 1 do
      for dx = 0 to cell_width - 1 do
        let is_joined = (dx = 0 && left) || (dx = cell_width - 1 && right) in
        let color = ink shelf.(row).[if is_joined then 1 else dx] in
        let dy = cell_height - rows + row in
        paint t ~x ~y ~dx ~dy ~opacity (Light.scale brightness color)
      done
    done
  ;;

  (* One row for each plank that is left, over what was in the jars. *)
  let draw_barricade t layer ~x ~y ~opacity ~planks =
    let brightness = brightness t layer ~x ~y ~least:0.75 in
    for dy = 0 to cell_height - 1 do
      for dx = 0 to cell_width - 1 do
        if dy < planks
        then (
          let shade = if ((dx / 2) + dy) mod 3 = 0 then 0.6 else 1. in
          paint t ~x ~y ~dx ~dy ~opacity (Light.scale (shade *. brightness) (steel ())))
        else
          paint
            t
            ~x
            ~y
            ~dx
            ~dy
            ~opacity:(0.8 *. opacity)
            (Light.scale (0.7 *. brightness) (spilled ()))
      done
    done
  ;;

  let draw_exit t layer ~x ~y ~opacity ~leads_out =
    let is_low = is_open (Cells.get t.known ~x ~y:(y - 1)) in
    let pattern =
      match (leads_out, is_low) with
      | true, true -> low_open_door
      | true, false -> open_door
      | false, true -> low_closed_door
      | false, false -> closed_door
    and brightness =
      match layer with
      | Sight when leads_out -> 1.
      | Sight | Memories -> brightness t layer ~x ~y ~least:0.8
    in
    draw_pattern t ~x ~y ~opacity ~brightness pattern
  ;;

  let[@inline] opacity_of t layer ~x ~y =
    let shown =
      match layer with
      | Memories -> t.memory
      | Sight -> t.presence
    in
    float (Cells.get shown ~x ~y) /. float Fade.most
  ;;

  (* First the ground, which hides nothing. The shape of things depends on what is known to
     be around, seen or not: it must not change with the light. *)
  let draw_low t scene layer theme ~x ~y =
    let opacity = opacity_of t layer ~x ~y in
    match Cells.get t.ground ~x ~y with
    | None | Some (Wall | Glass | Exit_closed | Exit_open) -> ()
    | Some (Floor | Generator _ | Shelf | Barricade _) ->
      draw_floor t scene layer theme ~x ~y
    | Some (Tracks { freshness }) ->
      draw_floor t scene layer theme ~x ~y;
      draw_tracks t ~x ~y ~opacity ~freshness
    | Some Daylight ->
      draw_floor t scene layer theme ~x ~y;
      for dy = 0 to cell_height - 1 do
        for dx = 0 to cell_width - 1 do
          paint t ~x ~y ~dx ~dy ~opacity:(0.5 *. opacity) (sunlight ())
        done
      done
    | Some Stairs_up ->
      draw_floor t scene layer theme ~x ~y;
      draw_stairs t layer ~x ~y ~opacity stairs_up
    | Some Stairs_down ->
      draw_floor t scene layer theme ~x ~y;
      draw_stairs t layer ~x ~y ~opacity stairs_down
  ;;

  (* Then what stands on it. *)
  let draw_high t scene layer theme ~x ~y =
    let opacity = opacity_of t layer ~x ~y in
    match Cells.get t.ground ~x ~y with
    | Some Wall -> draw_wall t scene layer theme ~x ~y
    | Some Glass -> draw_glass t scene layer theme ~x ~y
    | Some (Generator { lamps }) -> draw_generator t layer ~x ~y ~opacity ~lamps
    | Some Shelf -> draw_shelf t layer ~x ~y ~opacity
    | Some Exit_closed -> draw_exit t layer ~x ~y ~opacity ~leads_out:false
    | Some Exit_open -> draw_exit t layer ~x ~y ~opacity ~leads_out:true
    | Some (Barricade { planks }) -> draw_barricade t layer ~x ~y ~opacity ~planks
    | Some (Floor | Stairs_up | Stairs_down | Daylight | Tracks _) | None -> ()
  ;;

  let draw_memories t scene theme ~progress =
    look t t.memory (fun ~x ~y ->
      match Cells.get t.known ~x ~y with
      | None -> 0
      | Some _ ->
        (match Scene.sight scene ~x ~y with
         | Appears when Scene.remembered_before scene ~x ~y = None ->
           Float.to_int (progress *. float Fade.most)
         | Appears | Seen | Disappears | Unseen -> Fade.most));
    look t t.ground (fun ~x ~y ->
      match (Scene.sight scene ~x ~y, Cells.get t.known ~x ~y) with
      | Appears, Some known when progress < 1. ->
        Some (Option.value (Scene.remembered_before scene ~x ~y) ~default:known)
      | (Appears | Seen | Disappears | Unseen), known -> known);
    let every_place f =
      for y = -(t.top / cell_height) - 1 to ((t.height - t.top) / cell_height) + 1 do
        for x = -(t.left / cell_width) - 1 to (((2 * t.columns) - t.left) / cell_width) + 1 do
          (* What the player sees well hides them. *)
          if
            Cells.get t.ground ~x ~y <> None
            && not (Fade.of_cell t Sight ~x ~y).whole
          then f ~x ~y
        done
      done
    in
    every_place (fun ~x ~y -> draw_low t scene Memories theme ~x ~y);
    every_place (fun ~x ~y -> draw_high t scene Memories theme ~x ~y)
  ;;

  (* Whether there is something behind people, or under their feet, in a pixel. It is placed
     from the corner of the cell the player is on. *)
  let is_on_something t ~dx ~dy =
    let down i size = if i >= 0 then i / size else ((i + 1) / size) - 1 in
    let x = down dx cell_width
    and y = down dy cell_height in
    let from_front = ((y + 1) * cell_height) - dy in
    height_of_thing (Cells.get t.ground ~x ~y) >= from_front
    || height_of_thing (Cells.get t.ground ~x ~y:(y + 1)) >= from_front + cell_height
  ;;

  let draw_character t ~progress ({ role; x; y; _ } as character : Scene.character) =
    let is_player = x = 0 && y = 0 in
    let #(at_x, at_y) = on_the_way ~progress character in
    let left = pixels_across at_x
    and top = pixels_down at_y in
    let paint ~dx ~dy ~opacity color =
      paint t ~x:0 ~y:0 ~dx:(left + dx) ~dy:(top + dy) ~opacity color
    in
    let feet = 2 in
    for dx = 0 to cell_width - 1 do
      let is_end = dx < 2 || dx >= cell_width - 2 in
      if is_player && is_end
      then paint ~dx ~dy:feet ~opacity:0.8 (gold ())
      else paint ~dx ~dy:feet ~opacity:0.45 (black ());
      if is_player && not is_end then paint ~dx ~dy:(feet + 1) ~opacity:0.8 (gold ())
    done;
    let brightness =
      Float.max
        0.65
        (Lighting.brightness
           t.lighting
           ~x:(left + (cell_width / 2))
           ~y:(top + (cell_height / 2)))
    and pattern =
      match role with
      | Human -> human
      | Zombie -> zombie
    in
    let[@inline] shirt () =
      if is_player
      then gold ()
      else (
        match role with
        | Human -> human_shirt ()
        | Zombie -> zombie_shirt ())
    in
    let rows = Array.length pattern in
    for row = 0 to rows - 1 do
      let line = pattern.(row) in
      for column = 0 to String.length line - 1 do
        let letter = line.[column] in
        if letter <> '.'
        then (
          let dx = 2 + column
          and dy = feet + 1 - rows + row in
          let opacity =
            if is_on_something t ~dx:(left + dx) ~dy:(top + dy) then see_through else 1.
          in
          let color =
            match letter with
            | 't' -> Light.scale brightness (shirt ())
            | 'T' -> Light.scale (0.8 *. brightness) (shirt ())
            (* Eyes shine in the dark. *)
            | 'e' -> ink letter
            | _ -> Light.scale brightness (ink letter)
          in
          paint ~dx ~dy ~opacity color)
      done
    done
  ;;

  let draw t ?(progress = 1.) ?(age = Glow.fades) ?(time = 0.) scene ~columns ~height =
    let player = on_the_way ~progress (Scene.player scene) in
    start t ~columns ~height ~player;
    Lighting.update t.lighting scene ~time ~player;
    look t t.known (fun ~x ~y -> Scene.remembered scene ~x ~y);
    look t t.presence (fun ~x ~y ->
      match Scene.sight scene ~x ~y with
      | Seen -> Fade.most
      | Appears -> Float.to_int (progress *. float Fade.most)
      | Disappears -> Float.to_int ((1. -. progress) *. float Fade.most)
      | Unseen -> 0);
    let theme = Theme.of_floor (Scene.floor scene) in
    draw_memories t scene theme ~progress;
    look t t.ground (fun ~x ~y ->
      match Scene.sight scene ~x ~y with
      | Seen | Appears -> Scene.ground scene ~x ~y
      | Disappears when progress < 1. -> Cells.get t.known ~x ~y
      | Disappears | Unseen -> None);
    let reach = Scene.reach in
    for y = -reach to reach do
      for x = -reach to reach do
        draw_low t scene Sight theme ~x ~y
      done
    done;
    (* From the back to the front. *)
    let characters = Scene.characters scene in
    for y = -reach to reach do
      for x = -reach to reach do
        draw_high t scene Sight theme ~x ~y
      done;
      List.iter
        (fun (character : Scene.character) ->
          (* Between two rows, they are in front of what is in the first. *)
          if Int.min reach (Int.max character.y character.from_y) = y
          then draw_character t ~progress character)
        characters
    done;
    Glow.draw_heartbeat t.canvas scene ~age ~time;
    Glow.draw_scents t.canvas scene ~age ~time
  ;;

  let columns t = t.columns
  let height t = t.height
  let show t display = Canvas.show t.canvas display
  let get t ~x ~y = Light.to_color (Canvas.get t.canvas ~x ~y)

  let is_whole t scene =
    let all = ref true in
    for y = -Scene.reach to Scene.reach do
      for x = -Scene.reach to Scene.reach do
        match Scene.ground scene ~x ~y with
        | None | Some (Wall | Glass) -> ()
        | Some _ ->
          let left = t.left + (x * cell_width)
          and top = t.top + (y * cell_height) in
          (* Without the joint below it, a cell is still whole. *)
          let bottom = top + cell_height - 1 in
          if left < 0
             || top < 0
             || left + cell_width > 2 * t.columns
             || bottom > t.height
          then all := false
      done
    done;
    !all
  ;;
end :
sig
  (** A picture, and all that is needed to draw it. It is made to be drawn over and over:
      that takes no more memory. *)
  type t

  val create : unit -> t

  (** Replaces the picture with one of so many columns of characters and rows of pixels. The
      player is in the middle, and what doesn't fit is left out. [progress] goes from 0, when
      everyone is still where they come from and sees what they did there, to 1.

      Lights flicker, and scents and heartbeats move for as long as they are there: [age] is
      for how many seconds the scene has been shown, and [time] is in seconds as well, from
      anywhere. *)
  val draw
    :  t
    -> ?progress:float
    -> ?age:float
    -> ?time:float
    -> Scene.t
    -> columns:int
    -> height:int
    -> unit

  (** Puts it on the top left of the screen. *)
  val show : t -> Display.t -> unit

  (** Whether all that the scene has fits in the picture, except for the furthest walls. *)
  val is_whole : t -> Scene.t -> bool

  val columns : t -> int
  val height : t -> int

  (** The colour of a pixel. There are two of them side by side in a character. *)
  val get : t -> x:int -> y:int -> Color.t
end)
