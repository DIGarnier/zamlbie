(* Tells what a game looks like in a few lines, to compare how it is computed. *)

let digest bytes =
  let digest = ref 0 in
  for i = 0 to Bigarray.Array1.dim bytes - 1 do
    digest := ((!digest * 31) + bytes.{i}) land 0xff_ffff
  done;
  !digest
;;

let () =
  let sheet = Sheet.create ()
  and lighting = Lighting.create ()
  and picture = Picture.create ()
  and known = Cells.create ~outside:None
  and light = Bigarray.(Array1.create int8_unsigned c_layout (4 * Lighting.side * Lighting.side))
  and count = ref 0 in
  Walk.walk ~seed:4 ~views:160 (fun scene ~is_next ->
    incr count;
    let around = 12 in
    Cells.fill
      known
      ~left:(-around - 2)
      ~right:(around + 2)
      ~top:(-around - 2)
      ~bottom:(around + 2)
      (fun ~x ~y -> Scene.remembered scene ~x ~y);
    let painted = ref 0 in
    let (_ : bool) =
      Sheet.update
        sheet
        scene
        known
        ~left:(-around)
        ~right:around
        ~top:(-around)
        ~bottom:around
        ~patience:max_int
        ~f:(fun ~column:_ ~row:_ -> incr painted)
    in
    if !count mod 8 = 0
    then (
      let time = 0.31 *. float !count in
      Lighting.update lighting scene ~time ~player:#(0.25, 0.);
      Lighting.write lighting light;
      Picture.draw picture scene ~time ~columns:80 ~height:46;
      let shown = ref 0 in
      for y = 0 to 45 do
        for x = 0 to 159 do
          let color = Color.to_bits (Picture.get picture ~x ~y) in
          shown := ((!shown * 31) + color) land 0xff_ffff
        done
      done;
      Printf.printf
        "%d: %s, %b, %d painted, colours %d, finishes %d, light %d, picture %d\n"
        !count
        (News.status_line scene)
        is_next
        !painted
        (digest (Sheet.colors sheet))
        (digest (Sheet.finishes sheet))
        (digest light)
        !shown))
;;
