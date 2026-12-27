(** What someone does to a generator, seen up close in a corner of the terminal. *)

type t =
  | Breakers of
      { lamps : Sides.t;
        side : Sides.side;  (** Of the player. *)
        pulled : int  (** Of the breaker there, as in {!Repair.task}. *)
      }
  | Panel of Board.look

open struct
  let steel = Color.rgb ~r:26 ~g:36 ~b:38
  let machine = Color.rgb ~r:98 ~g:122 ~b:164
  let light = Color.rgb ~r:255 ~g:214 ~b:96
  let red = Color.rgb ~r:206 ~g:30 ~b:34
  let chosen = Color.rgb ~r:52 ~g:96 ~b:106
  let copper = Color.rgb ~r:120 ~g:132 ~b:130
  let pale = Color.rgb ~r:235 ~g:245 ~b:240
  let dark = Color.rgb ~r:4 ~g:7 ~b:10
  let width = 20
  let write display ~x ~y ~ink ~paper = Display.text display ~x ~y (Bold { ink; paper })

  let fill display ~left ~top ~rows =
    for y = top to top + rows - 1 do
      write display ~x:left ~y ~ink:pale ~paper:steel (String.make width ' ')
    done
  ;;

  let draw_breakers display ~left ~top ~lamps ~side ~pulled =
    write display ~x:(left + 8) ~y:(top + 2) ~ink:dark ~paper:machine "    ";
    let flipped = Sides.flipped_by lamps side in
    List.iter
      (fun other ->
        let x = left + 8 + (6 * Sides.dx other)
        and y = top + 2 + Sides.dy other in
        let mark = if other = side then " @  " else if List.mem other flipped then " +  " else "    " in
        match Sides.get lamps other with
        | No_lamp -> ()
        | Dark -> write display ~x ~y ~ink:pale ~paper:red mark
        | Lit -> write display ~x ~y ~ink:dark ~paper:light mark)
      Sides.all;
    let y = top + 6 in
    if pulled = 0
    then write display ~x:(left + 4) ~y ~ink:pale ~paper:steel "SPACE pulls"
    else (
      let full = width - 2 in
      let done_ = pulled * full / 100 in
      write display ~x:(left + 1) ~y ~ink:dark ~paper:light (String.make done_ ' ');
      write display ~x:(left + 1 + done_) ~y ~ink:dark ~paper:dark (String.make (full - done_) ' '))
  ;;

  let draw_cell display ~x ~y { Puzzle.face; quarters; is_lit } ~ground =
    let paper = if is_lit then light else copper in
    let wire ~x ~y = write display ~x ~y ~ink:dark ~paper "  " in
    (* Directions go around from the top, as quarters do. *)
    let has direction =
      match face with
      | Bent -> direction = quarters || direction = (quarters + 1) land 3
      | Straight -> direction land 1 <> quarters land 1
      | Bulb -> false
    in
    for row = 0 to 2 do
      write display ~x ~y:(y + row) ~ink:dark ~paper:ground "      "
    done;
    (match face with
     | Straight | Bent -> wire ~x:(x + 2) ~y:(y + 1)
     | Bulb ->
       let paper = if is_lit then light else red in
       write display ~x:(x + 1) ~y ~ink:dark ~paper "    ";
       write display ~x:(x + 1) ~y:(y + 1) ~ink:dark ~paper "    ");
    if has 0 then wire ~x:(x + 2) ~y;
    if has 1 then wire ~x:(x + 4) ~y:(y + 1);
    if has 2 then wire ~x:(x + 2) ~y:(y + 2);
    if has 3 then wire ~x ~y:(y + 1)
  ;;

  let draw_panel display ~left ~top { Board.panel; cursor } =
    write display ~x:(left + 1) ~y:top ~ink:light ~paper:steel (if Panel.is_solved panel then "It works!" else Panel.title panel);
    for i = 0 to Puzzle.cells - 1 do
      draw_cell
        display
        ~x:(left + 1 + (6 * (i mod Puzzle.size)))
        ~y:(top + 1 + (3 * (i / Puzzle.size)))
        (Panel.cell panel i)
        ~ground:(if cursor = Some i then chosen else steel)
    done;
    if Panel.has_ends panel
    then (
      let ending ~x ~paper = write display ~x ~y:(top + 5) ~ink:dark ~paper ">" in
      ending ~x:left ~paper:light;
      ending ~x:(left + width - 1) ~paper:(if Panel.is_solved panel then light else red));
    if Option.is_some cursor
    then write display ~x:(left + 1) ~y:(top + 10) ~ink:pale ~paper:steel "Hold SPACE: out"
  ;;
end

(** Over what is there, above the last row. *)
let draw display t =
  let rows =
    match t with
    | Breakers _ -> 7
    | Panel _ -> 11
  in
  let left = Display.columns display - width - 1
  and top = Display.rows display - rows - 2 in
  fill display ~left ~top ~rows;
  match t with
  | Breakers { lamps; side; pulled } ->
    draw_breakers display ~left ~top ~lamps ~side ~pulled
  | Panel look -> draw_panel display ~left ~top look
;;
