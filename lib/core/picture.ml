(** Draws a scene in 2.5D: seen from above and a little from the front, so that walls
    have a height. What is made of many cells, such as walls, floors or a row of racks, is
    drawn as one thing: the shape of a cell depends on those around it. *)

open struct
  let cell_width = Cells.width
  let cell_height = Cells.height
  let unseen () = Light.rgb 4 7 10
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
    t.top <- (2 * (height / 4)) - pixels_down y
  ;;

  (* All the cells that show, and those around them: the shape of a wall depends on what is up
     to two cells away. *)
  let look t cells f =
    let margin = 4 in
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
        (Light.scale 0.5 (Light.mix color (Light.grey color) ~amount:0.35))
        (Light.rgb 6 16 30)
        ~amount:0.2
  ;;

  (* The same light for a whole thing, for it to stay easy to recognise. *)
  let[@inline] brightness t layer ~x ~y ~least =
    match layer with
    | Sight ->
      let light =
        Lighting.brightness
          t.lighting
          ~x:((x * cell_width) + (cell_width / 2))
          ~y:((y * cell_height) + (cell_height / 2))
      in
      Float.max (float least /. 100.) (Unboxed.to_float light)
    | Memories -> 0.36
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
      let solid = Tile.is_solid (Cells.get t.known ~x ~y) in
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

  let[@inline] opacity_of t layer ~x ~y =
    let shown =
      match layer with
      | Memories -> t.memory
      | Sight -> t.presence
    in
    float (Cells.get shown ~x ~y) /. float Fade.most
  ;;

  (* The shape of things depends on what is known to be around, seen or not: it must not
     change with the light. *)
  let draw_cell
    t
    layer
    ~x
    ~y
    (draw : Scene.ground -> x:int -> y:int -> Tile.paint @ local -> unit)
    =
    match Cells.get t.ground ~x ~y with
    | None -> ()
    | Some ground ->
      let fade = Fade.of_cell t layer ~x ~y
      and opacity_of_cell = opacity_of t layer ~x ~y in
      let paint #{ Tile.dx; dy; plan; least; opacity; color } =
        let color =
          if least = 0
          then shine t layer ~x ~y ~dx ~dy color
          else Light.scale (brightness t layer ~x ~y ~least) color
        and shown =
          if plan = Tile.whole
          then opacity_of_cell
          else Unboxed.to_float (Fade.opacity fade ~dx ~dy:plan)
        in
        paint t ~x ~y ~dx ~dy ~opacity:(Unboxed.to_float opacity *. shown) color [@nontail]
      in
      draw ground ~x ~y paint [@nontail]
  ;;

  let draw_memories t scene ~draw_low ~draw_high ~progress =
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
      (* Walls go out of their cells, and can show when those don't. *)
      let further = 1 + (Tile.most_behind / cell_height) in
      for y = -(t.top / cell_height) - 2 to ((t.height - t.top) / cell_height) + further do
        for x = -(t.left / cell_width) - 1 to (((2 * t.columns) - t.left) / cell_width) + 1 do
          (* What the player sees well hides them. *)
          if
            Cells.get t.ground ~x ~y <> None
            && not (Fade.of_cell t Sight ~x ~y).whole
          then f ~x ~y
        done
      done
    in
    every_place (fun ~x ~y -> draw_cell t Memories ~x ~y draw_low);
    every_place (fun ~x ~y -> draw_cell t Memories ~x ~y draw_high)
  ;;

  (* Whether there is something behind people, or under their feet, in a pixel. It is placed
     from the corner of the cell the player is on. They are in the cell [#(at_x, at_y)]. *)
  let is_on_something t ~at:#(at_x, at_y) ~dx ~dy =
    let down i size = if i >= 0 then i / size else ((i + 1) / size) - 1 in
    let x = down dx cell_width
    and y = down dy cell_height in
    let from_front = ((y + 1) * cell_height) - dy in
    let shows y ~height =
      let thing = Cells.get t.ground ~x ~y in
      Tile.height_of_thing thing >= height
      && ((x = at_x && y = at_y) || not (Tile.is_only_seen_under thing))
    in
    shows y ~height:from_front || shows (y + 1) ~height:(from_front + cell_height)
  ;;

  let draw_character t ~progress ({ role; is_blind; x; y; _ } as character : Scene.character) =
    let is_player = x = 0 && y = 0 in
    let #(at_x, at_y) = on_the_way ~progress character in
    let left = pixels_across at_x
    and top = pixels_down at_y in
    let nearest at = Float.to_int (Float.floor (at +. 0.5)) in
    let at = #(nearest at_x, nearest at_y) in
    let light =
      Lighting.brightness
        t.lighting
        ~x:(left + (cell_width / 2))
        ~y:(top + (cell_height / 2))
    in
    let paint ~is_solid #{ Tile.dx; dy; plan = _; least; opacity; color } =
      let brightness =
        if least = 100
        then 1.
        else Float.max (float least /. 100.) (Unboxed.to_float light)
      in
      let dx = left + dx
      and dy = top + dy in
      let shown =
        if (not is_solid) && is_on_something t ~at ~dx ~dy then Person.see_through else 1.
      in
      paint
        t
        ~x:0
        ~y:0
        ~dx
        ~dy
        ~opacity:(Unboxed.to_float opacity *. shown)
        (Light.scale brightness color) [@nontail]
    in
    Person.draw_marker ~is_player (fun pixel -> paint ~is_solid:true pixel);
    Person.draw role ~is_blind ~is_player (fun pixel -> paint ~is_solid:false pixel) [@nontail]
  ;;

  let draw_stairs t scene ~age ~time =
    Glow.stairs scene ~age ~time (fun ~strength (at_x, at_y) ->
      let reach = Float.to_int Glow.radius_of_stairs in
      (* Pixels are half as wide as high. *)
      for down = -(reach / 2) to reach / 2 do
        for across = -reach to reach do
          let x = float across +. 0.5
          and y = 2. *. (float down +. 0.5) in
          let opacity = strength *. Glow.sign_of_stairs ~x ~y in
          if opacity > 0.004
          then
            paint
              t
              ~x:at_x
              ~y:at_y
              ~dx:((cell_width / 2) + across)
              ~dy:((cell_height / 2) + down)
              ~opacity
              (Glow.light_of_stairs ())
        done
      done)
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
    let lab = Tile.lab scene t.known in
    let draw_low = Tile.draw_low lab
    and draw_high = Tile.draw_high lab in
    draw_memories t scene ~draw_low ~draw_high ~progress;
    look t t.ground (fun ~x ~y ->
      match Scene.sight scene ~x ~y with
      | Seen | Appears -> Scene.ground scene ~x ~y
      | Disappears when progress < 1. -> Cells.get t.known ~x ~y
      | Disappears | Unseen -> None);
    let reach = Scene.reach in
    for y = -reach to reach do
      for x = -reach to reach do
        draw_cell t Sight ~x ~y draw_low
      done
    done;
    (* From the back to the front. *)
    let characters = Scene.characters scene in
    for y = -reach to reach do
      for x = -reach to reach do
        draw_cell t Sight ~x ~y draw_high
      done;
      List.iter
        (fun (character : Scene.character) ->
          (* Between two rows, they are in front of what is in the first. *)
          if Int.min reach (Int.max character.y character.from_y) = y
          then draw_character t ~progress character)
        characters
    done;
    draw_stairs t scene ~age ~time;
    Glow.draw_blindness t.canvas scene ~time;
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
