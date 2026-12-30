(** The screen of the player. The graphics card draws it again each time the screen can show
    something new, however rarely the server sends a view: people and what the player looks
    at glide, light flickers, and what is seen fades into what is remembered. All that is
    painted here is kept in a {!Sheet}. *)

open Js_of_ocaml

include (struct
  (* What only changes when the page loses the graphics card, as phones do when they show
     something else. *)
  type graphics =
    { gl : Gl.t;
      cells : Gl.Program.t;
      glow : Gl.Program.t;
      glow_on_screen : Gl.Program.t;
      sign_of_stairs : Gl.Program.t;
      pictures : Gl.Pictures.t;
      colors : Gl.Texture.t;
      finishes : Gl.Texture.t;
      lights : Gl.Texture.t;
      sights : Gl.Texture.t;
      smoke : Gl.Texture.t
    }

  (* How much of a cell the player sees and remembers now, and what it is on its way to.
     There is one for each slot of the sheet. *)
  type sight =
    { mutable place : int;
      mutable seen : float;
      mutable remembered : float;
      mutable is_seen : bool;
      mutable is_known : bool;
      mutable is_solid : bool
    }

  (* All the cells to draw, which stay the same until the next view: the ground, then what
     stands on it from the back to the front. People come in between, so this is where each
     row ends. *)
  type arrangement =
    { numbers : Gl.numbers;
      row_ends : int array;
      mutable wide : float;
      mutable high : float
    }

  type shown =
    { scene : Scene.t;
      motion : Motion.t;
      since : float
    }

  type t =
    { canvas : Dom_html.canvasElement Js.t;
      sheet : Sheet.t;
      lighting : Lighting.t;
      known : Scene.ground option Cells.t;
      light_bytes : Sheet.bytes;
      sight_bytes : Sheet.bytes;
      sights : sight array;
      (* The slots where it changes. *)
      mutable fading : int list;
      arrangement : arrangement;
      mutable is_arranged : bool;
      mutable last_light : float;
      mutable graphics : graphics option;
      mutable shown : shown option;
      (* The sheet is behind on stains. *)
      mutable is_behind : bool;
      mutable last_frame : float;
      (* Where the player leans, before they go. *)
      mutable lean_x : float;
      mutable lean_y : float
    }

  (* In a picture of the screen, how many cells there are on each side of the player. *)
  let around_columns = (Sheet.columns / 2) - 1
  let around_rows = (Sheet.rows / 2) - 1

  (* As high as they are deep, and people. *)
  let most_pictures = (2 * Sheet.columns * Sheet.rows) + 512

  (* For each picture, see [Shaders.corners]. *)
  let numbers_of_picture = [ 2; 2; 2 ]
  let size_of_picture = 6
  let new_bytes size = Bigarray.(Array1.create int8_unsigned c_layout size)

  let start_graphics canvas sheet =
    Option.map
      (fun gl ->
        let texture = Gl.Texture.create gl in
        let sheet_texture ~slot format =
          texture
            ~slot
            format
            ~width:Sheet.width
            ~height:Sheet.height
            ~smooth:false
            ~repeats:false
        in
        let colors = sheet_texture ~slot:0 Four
        and finishes = sheet_texture ~slot:1 Two
        and lights =
          let width = Lighting.side in
          texture ~slot:2 Four ~width ~height:width ~smooth:true ~repeats:false
        and sights =
          let width = Sheet.columns
          and height = Sheet.rows in
          texture ~slot:3 Four ~width ~height ~smooth:true ~repeats:true
        and smoke =
          texture ~slot:4 Four ~width:160 ~height:96 ~smooth:true ~repeats:false
        in
        Gl.Texture.write colors (Sheet.colors sheet);
        Gl.Texture.write finishes (Sheet.finishes sheet);
        let cells =
          Gl.Program.create gl ~corners:Shaders.corners ~pixels:Shaders.pixels
        and glow =
          Gl.Program.create gl ~corners:Shaders.everywhere ~pixels:Shaders.glow
        and glow_on_screen =
          Gl.Program.create gl ~corners:Shaders.everywhere ~pixels:Shaders.glow_on_screen
        and sign_of_stairs =
          Gl.Program.create gl ~corners:Shaders.around_a_place ~pixels:Shaders.sign_of_stairs
        in
        Gl.Program.use cells;
        List.iteri
          (fun slot name -> Gl.Program.set_texture cells name ~slot)
          [ "colors"; "finishes"; "lights"; "sights" ];
        Gl.Program.use glow_on_screen;
        Gl.Program.set_texture glow_on_screen "glow" ~slot:4;
        let pictures = Gl.Pictures.create gl ~numbers:numbers_of_picture ~most:most_pictures in
        { gl; cells; glow; glow_on_screen; sign_of_stairs; pictures;
          colors; finishes; lights; sights; smoke })
      (Gl.of_canvas canvas)
  ;;

  let create canvas =
    let sheet = Sheet.create () in
    Option.map
      (fun graphics ->
        let t =
          { canvas;
            sheet;
            lighting = Lighting.create ();
            known = Cells.create ~outside:None;
            light_bytes = new_bytes (4 * Lighting.side * Lighting.side);
            sight_bytes = new_bytes (4 * Sheet.columns * Sheet.rows);
            sights =
              Array.init (Sheet.columns * Sheet.rows) (fun _ ->
                { place = -1;
                  seen = 0.;
                  remembered = 0.;
                  is_seen = false;
                  is_known = false;
                  is_solid = false
                });
            fading = [];
            arrangement =
              { numbers =
                  Bigarray.(Array1.create float32 c_layout (size_of_picture * most_pictures));
                row_ends = Array.make ((2 * around_rows) + 1) 0;
                wide = 0.;
                high = 0.
              };
            is_arranged = false;
            last_light = 0.;
            graphics = Some graphics;
            shown = None;
            is_behind = false;
            last_frame = 0.;
            lean_x = 0.;
            lean_y = 0.
          }
        in
        let on name f =
          ignore
            (Dom_events.listen canvas (Dom_events.Typ.make name) (fun _ _ ->
               f ();
               (* Or else the page never gets it back. *)
               false)
             : Dom_events.listener)
        in
        on "webglcontextlost" (fun () -> t.graphics <- None);
        on "webglcontextrestored" (fun () ->
          t.graphics <- start_graphics canvas t.sheet;
          (* All that it had is lost. *)
          t.last_light <- 0.;
          Option.iter
            (fun ({ sights; _ } : graphics) -> Gl.Texture.write sights t.sight_bytes)
            t.graphics);
        t)
      (start_graphics canvas sheet)
  ;;

  (* Places repeat, but never as close as they are here. *)
  let slot_of scene ~x ~y =
    let #(at_x, at_y) = Scene.place scene ~x ~y in
    (Sheet.row_of_place at_y * Sheet.columns) + Sheet.column_of_place at_x
  ;;

  let place_of scene ~x ~y =
    let #(at_x, at_y) = Scene.place scene ~x ~y in
    (((Scene.floor scene * 4096) + at_y) * 4096) + at_x
  ;;

  (* Without waiting for all stains, unless it is all new. *)
  let paint t scene ~patience =
    let is_done =
      Sheet.update
        t.sheet
        scene
        t.known
        ~left:(-around_columns)
        ~right:around_columns
        ~top:(-around_rows)
        ~bottom:around_rows
        ~patience
        ~f:(fun ~column ~row ->
          Option.iter
            (fun ({ colors; finishes; _ } : graphics) ->
              let x = column * Sheet.slot_width
              and y = row * Sheet.slot_height
              and width = Sheet.slot_width
              and height = Sheet.slot_height in
              Gl.Texture.write_part colors (Sheet.colors t.sheet) ~x ~y ~width ~height;
              Gl.Texture.write_part finishes (Sheet.finishes t.sheet) ~x ~y ~width ~height)
            t.graphics)
    in
    t.is_behind <- not is_done
  ;;

  (* In four bytes for each cell: how much of it is seen, how much for the ground around it,
     which must not depend on which of the walls are, how much is remembered, and how high it
     is. *)
  let write_sight t slot =
    let { seen; remembered; is_solid; _ } = t.sights.(slot)
    and bytes = t.sight_bytes
    and byte k = Float.to_int ((255. *. k) +. 0.5) in
    bytes.{4 * slot} <- byte seen;
    bytes.{(4 * slot) + 1} <- (if is_solid then 255 else byte seen);
    bytes.{(4 * slot) + 2} <- byte remembered
  ;;

  let goal is_there = if is_there then 1. else 0.
  let is_settled { seen; remembered; is_seen; is_known; _ } =
    seen = goal is_seen && remembered = goal is_known
  ;;

  let look t scene =
    t.fading <- [];
    for y = -around_rows - 1 to around_rows do
      for x = -around_columns - 1 to around_columns do
        let slot = slot_of scene ~x ~y
        and place = place_of scene ~x ~y
        and known = Cells.get t.known ~x ~y in
        let sight = t.sights.(slot) in
        if sight.place <> place
        then (
          sight.place <- place;
          sight.seen <- 0.;
          sight.remembered <- 0.);
        sight.is_seen <- Option.is_some (Scene.ground scene ~x ~y);
        sight.is_known <- Option.is_some known;
        sight.is_solid <- Tile.is_solid known;
        t.sight_bytes.{(4 * slot) + 3}
        <- (16 * Tile.height_of_thing known) + Bool.to_int (Tile.is_only_seen_under known);
        write_sight t slot;
        if not (is_settled sight) then t.fading <- slot :: t.fading
      done
    done;
    Option.iter
      (fun ({ sights; _ } : graphics) -> Gl.Texture.write sights t.sight_bytes)
      t.graphics
  ;;

  let show t scene ~is_next ~now ~duration =
    let before =
      match t.shown with
      | Some { scene = before; motion; _ }
        when is_next && Scene.floor before = Scene.floor scene -> Some motion
      | Some _ | None -> None
    in
    if not is_next then Array.iter (fun sight -> sight.place <- -1) t.sights;
    t.shown <- Some { scene; motion = Motion.next ?before scene ~now ~duration; since = now };
    (* The shape of a wall depends on what is up to two cells away. *)
    let margin = 4 in
    Cells.fill
      t.known
      ~left:(-around_columns - margin)
      ~right:(around_columns + margin)
      ~top:(-around_rows - margin)
      ~bottom:(around_rows + margin)
      (fun ~x ~y -> Scene.remembered scene ~x ~y);
    paint t scene ~patience:0;
    look t scene;
    t.is_arranged <- false;
    (* It is placed from the player, who may have moved. *)
    t.last_light <- 0.
  ;;

  let hide t = t.shown <- None

  (* In seconds. *)
  let fades = 0.3

  (* What the player sees comes and goes little by little. *)
  let fade t (graphics : graphics) ~elapsed =
    if t.fading <> []
    then (
      let step = elapsed /. fades in
      let towards goal now =
        if goal > now then Float.min goal (now +. step) else Float.max goal (now -. step)
      in
      t.fading
      <- List.filter
           (fun slot ->
             let sight = t.sights.(slot) in
             sight.seen <- towards (goal sight.is_seen) sight.seen;
             sight.remembered <- towards (goal sight.is_known) sight.remembered;
             write_sight t slot;
             not (is_settled sight))
           t.fading;
      Gl.Texture.write graphics.sights t.sight_bytes)
  ;;

  let write_picture (numbers : Gl.numbers) i kind ~x ~y ~column ~row ~shown =
    let i = size_of_picture * i in
    numbers.{i} <- x;
    numbers.{i + 1} <- y;
    numbers.{i + 2} <- float column;
    numbers.{i + 3} <- float row;
    numbers.{i + 4} <- float kind;
    numbers.{i + 5} <- shown
  ;;

  (* Only what shows on a screen of so many cells, wherever the player is on their way to the
     cell where they are now. *)
  let arrange t scene ~wide ~high =
    let { numbers; row_ends; _ } = t.arrangement
    and count = ref 0 in
    let add kind ~x ~y ~column ~row =
      write_picture numbers !count kind ~x:(float x) ~y:(float y) ~column ~row ~shown:1.;
      incr count
    and #(at_x, at_y) = Scene.place scene ~x:0 ~y:0
    (* Who is late can be some cells away. *)
    and margin = 4 in
    let columns = Int.min around_columns (Float.to_int (wide /. 2.) + margin)
    and rows = Int.min around_rows (Float.to_int (high /. 2.) + margin) in
    let every_cell y f =
      for x = -columns to columns do
        match Cells.get t.known ~x ~y with
        | None -> ()
        | Some ground ->
          let column = Sheet.column_of_place (at_x + x)
          and row = Sheet.row_of_place (at_y + y) in
          f ground ~x ~column ~row
      done
    in
    for y = -rows to rows do
      every_cell y (fun ground ~x ~column ~row ->
        if not (Tile.is_solid (Some ground)) then add Shaders.ground ~x ~y ~column ~row;
        let add_light column = add Shaders.tracks ~x ~y ~column ~row:Sheet.rows in
        match Scene.ground scene ~x ~y with
        | Some (Tracks { freshness }) -> add_light (Sheet.tracks ~freshness)
        | Some Fuse_light -> add_light Sheet.fuse_light
        | Some Flare_light -> add_light Sheet.flare_light
        | Some _ | None -> ())
    done;
    for y = -around_rows to around_rows do
      if abs y <= rows
      then
        every_cell y (fun ground ~x ~column ~row ->
          match ground with
          | Wall | Glass -> add Shaders.solid_things ~x ~y ~column ~row
          | Generator _ | Shelf | Barricade _ | Exit_closed | Exit_open | Stairs_up ->
            add Shaders.things ~x ~y ~column ~row
          | Floor | Stairs_down | Daylight | Fuse_light | Flare_light | Tracks _ -> ());
      row_ends.(y + around_rows) <- !count
    done;
    t.arrangement.wide <- wide;
    t.arrangement.high <- high;
    t.is_arranged <- true
  ;;

  (* Puts people between what is behind them and what is in front. Returns how many pictures
     there are. *)
  let place_pictures t { motion; _ } (graphics : graphics) ~now =
    let { numbers = cells; row_ends; _ } = t.arrangement
    and numbers = Gl.Pictures.numbers graphics.pictures in
    (* How many pictures there are, and how many of them are cells. *)
    let count = ref 0
    and placed = ref 0 in
    let place_cells ~until =
      let length = until - !placed in
      if length > 0
      then (
        let part (numbers : Gl.numbers) ~from =
          Bigarray.Array1.sub numbers (size_of_picture * from) (size_of_picture * length)
        in
        Bigarray.Array1.blit (part cells ~from:!placed) (part numbers ~from:!count);
        count := !count + length;
        placed := until)
    and add kind ~x ~y ~column ~shown =
      if !count < most_pictures
      then (
        write_picture numbers !count kind ~x ~y ~column ~row:Sheet.rows ~shown;
        incr count)
    in
    let place_person ({ character; is_new; _ } : Motion.person) ~late_x ~feet =
      let is_player = character.x = 0 && character.y = 0 in
      let x = float character.x +. late_x
      and shown = if is_new then Motion.progress motion ~now ~over:0.2 else 1.
      and column = Sheet.person character.role ~is_blind:character.is_blind ~is_player in
      add Shaders.marker ~x ~y:feet ~column ~shown;
      let x = if is_player then x +. t.lean_x else x
      and y = if is_player then feet +. t.lean_y else feet in
      add Shaders.person ~x ~y ~column ~shown
    in
    Motion.people motion
    |> List.map (fun (person : Motion.person) ->
      let #(late_x, late_y) = Motion.offset motion person ~now in
      (person, late_x, float person.character.y +. late_y))
    |> List.sort (fun (_, _, a) (_, _, b) -> Float.compare a b)
    |> List.iter (fun (person, late_x, feet) ->
      (* Between two rows, they are in front of what is in the first. *)
      let row = Float.to_int (Float.ceil (feet -. 0.02)) in
      let row = Int.max (-around_rows) (Int.min around_rows row) in
      place_cells ~until:row_ends.(row + around_rows);
      place_person person ~late_x ~feet);
    place_cells ~until:row_ends.(2 * around_rows);
    !count
  ;;

  (* As often as anyone could tell. *)
  let light_duration = 1. /. 45.

  let light t scene (graphics : graphics) ~now ~player =
    if now -. t.last_light >= light_duration
    then (
      t.last_light <- now;
      Lighting.update t.lighting scene ~time:now ~player;
      Lighting.write t.lighting t.light_bytes;
      Gl.Texture.write graphics.lights t.light_bytes)
  ;;

  (* On the staircase that a lost zombie should take. The camera and the screen are in cells. *)
  let draw_stairs { gl; sign_of_stairs; _ } { scene; since; _ } ~now ~camera:#(x, y) ~wide ~high =
    Glow.stairs scene ~age:(now -. since) ~time:now (fun ~strength (at_x, at_y) ->
      let on_screen cells size = 2. *. cells /. size in
      Gl.Program.use sign_of_stairs;
      Gl.Program.set_pair
        sign_of_stairs
        "middle"
        (on_screen (float at_x +. 0.5 -. x) wide)
        (on_screen (float at_y +. 0.5 -. y) high);
      (* A pixel is twice as high as wide. *)
      Gl.Program.set_pair
        sign_of_stairs
        "radius"
        (on_screen (Glow.radius_of_stairs /. float Cells.width) wide)
        (on_screen (Glow.radius_of_stairs /. (2. *. float Cells.height)) high);
      Gl.Program.set sign_of_stairs "strength" strength;
      Gl.Program.set_color sign_of_stairs "color" (Glow.light_of_stairs ());
      Gl.draw_everywhere gl)
  ;;

  let draw_glow (graphics : graphics) { scene; since; _ } ~now ~width ~height =
    let age = now -. since in
    let #(strength, squeeze) = Glow.heartbeat scene ~age ~time:now
    and scents = [| (0., 0.); (0., 0.) |]
    and count = ref 0 in
    Glow.scents scene ~age (fun ~strength arc ->
      scents.(!count) <- (Glow.degrees arc, strength);
      incr count);
    if strength > 0. || !count > 0
    then (
      let { gl; glow; glow_on_screen; smoke; _ } = graphics in
      Gl.hide_what_is_behind gl;
      Gl.Program.use glow;
      Gl.Program.set glow "time" now;
      Gl.Program.set glow "ratio" (float width /. float height);
      Gl.Program.set_pair glow "heart" strength squeeze;
      Array.iter2
        (fun name (degrees, strength) -> Gl.Program.set_pair glow name degrees strength)
        [| "scent"; "scent_before" |]
        scents;
      Gl.Texture.draw_in smoke (fun () -> Gl.draw_everywhere gl);
      Gl.let_things_behind_show gl;
      Gl.draw_on_screen gl ~width ~height;
      Gl.Program.use glow_on_screen;
      Gl.draw_everywhere gl)
  ;;

  (* How many pixels of the screen there are across one of the sheet, which is twice as high.
     All that the player sees must fit, but not at the price of being tiny: on a phone that is
     held upright, what is far on the sides is left out. *)
  let zoom ~width ~height =
    let width = float width
    and height = float height in
    let across cells = width /. (cells *. float Cells.width)
    and down cells = height /. (cells *. 2. *. float Cells.height) in
    Float.min (across 13.) (down 22.5)
    |> Float.max (Float.min (across 23.) (down 22.5))
    (* Nothing is painted further. *)
    |> Float.max (across (float ((2 * around_columns) - 1)))
    |> Float.max (down (float ((2 * around_rows) - 1)))
  ;;

  let lean t ~elapsed:elapsed ~towards:#(x, y) =
    let k = 1. -. Float.exp (-.elapsed /. 0.06) in
    t.lean_x <- t.lean_x +. ((x -. t.lean_x) *. k);
    t.lean_y <- t.lean_y +. ((y -. t.lean_y) *. k)
  ;;

  let draw t ~now ~leans =
    let elapsed = Float.max 0. (Float.min 0.1 (now -. t.last_frame)) in
    t.last_frame <- now;
    let width = t.canvas##.width
    and height = t.canvas##.height in
    match (t.graphics, t.shown) with
    | None, _ -> ()
    | Some { gl; _ }, None -> Gl.clear gl ~width ~height (Light.rgb 4 7 10)
    | Some graphics, Some ({ scene; motion; _ } as shown) ->
      let { gl; cells; pictures; _ } = graphics in
      if t.is_behind then paint t scene ~patience:2;
      lean t ~elapsed ~towards:leans;
      fade t graphics ~elapsed;
      let #(player_x, player_y) as player = Motion.player motion ~now in
      light t scene graphics ~now ~player;
      let zoom = zoom ~width ~height in
      let wide = float width /. (zoom *. float Cells.width)
      and high = float height /. (2. *. zoom *. float Cells.height) in
      if (not t.is_arranged) || t.arrangement.wide <> wide || t.arrangement.high <> high
      then arrange t scene ~wide ~high;
      let count = place_pictures t shown graphics ~now in
      Gl.clear gl ~width ~height (Light.rgb 4 7 10);
      Gl.let_things_behind_show gl;
      Gl.Program.use cells;
      let #(camera_x, camera_y) as camera = #(player_x +. 0.5, player_y +. 0.25) in
      Gl.Program.set_pair cells "camera" camera_x camera_y;
      Gl.Program.set_pair cells "screen" wide high;
      Gl.Program.set_pair cells "zoom" zoom (2. *. zoom);
      let #(at_x, at_y) = Scene.place scene ~x:0 ~y:0 in
      Gl.Program.set_pair
        cells
        "place"
        (float (Sheet.column_of_place at_x))
        (float (Sheet.row_of_place at_y));
      Gl.Pictures.draw pictures ~count;
      draw_stairs graphics shown ~now ~camera ~wide ~high;
      draw_glow graphics shown ~now ~width ~height
  ;;
end :
sig
  type t

  (** [None] in a browser that can't use the graphics card. *)
  val create : Dom_html.canvasElement Js.t -> t option

  (** Goes on from what is on the screen, unless this is not the next scene. Times are in
      seconds. People walk for [duration]. *)
  val show : t -> Scene.t -> is_next:bool -> now:float -> duration:float -> unit

  (** Shows nothing until there is another scene. *)
  val hide : t -> unit

  (** Draws a frame, in all the canvas. The player [leans] by as many cells where they are
      about to go. *)
  val draw : t -> now:float -> leans:#(float * float) -> unit
end)
