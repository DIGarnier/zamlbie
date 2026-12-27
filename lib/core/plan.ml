(** What someone does to a generator, seen up close in a corner of the terminal. *)

type t =
  | Breakers of
      { lamps : Sides.t;
        side : Sides.side  (** Of the player. *)
      }
  | Panel of Wiring.t

open struct
  let steel = Color.rgb ~r:26 ~g:36 ~b:38
  let machine = Color.rgb ~r:98 ~g:122 ~b:164
  let light = Color.rgb ~r:255 ~g:214 ~b:96
  let red = Color.rgb ~r:206 ~g:30 ~b:34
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

  let draw_breakers display ~left ~top ~lamps ~side =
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
      Sides.all
  ;;

  let draw_panel display ~left ~top wiring =
    let live = Wiring.live wiring
    and is_solved = Wiring.is_solved wiring in
    let wire ~x ~y paper = write display ~x ~y ~ink:dark ~paper "  " in
    for i = 0 to Wiring.tiles - 1 do
      let x = left + 1 + (6 * (i mod Wiring.size))
      and y = top + (3 * (i / Wiring.size)) in
      let paper = if List.mem i live then light else copper in
      write display ~x ~y ~ink:copper ~paper:steel (string_of_int (i + 1));
      let turned = Wiring.quarters wiring i in
      let has direction =
        if Wiring.is_bent wiring i
        then direction = turned || direction = (turned + 1) land 3
        else direction land 1 <> turned land 1
      in
      wire ~x:(x + 2) ~y:(y + 1) paper;
      if has 0 then wire ~x:(x + 2) ~y paper;
      if has 1 then wire ~x:(x + 4) ~y:(y + 1) paper;
      if has 2 then wire ~x:(x + 2) ~y:(y + 2) paper;
      if has 3 then wire ~x ~y:(y + 1) paper
    done;
    write display ~x:left ~y:(top + 4) ~ink:dark ~paper:light ">";
    write
      display
      ~x:(left + width - 1)
      ~y:(top + 4)
      ~ink:dark
      ~paper:(if is_solved then light else red)
      ">"
  ;;
end

(** Over what is there, above the last row. *)
let draw display t =
  let rows =
    match t with
    | Breakers _ -> 5
    | Panel _ -> 9
  in
  let left = Display.columns display - width - 1
  and top = Display.rows display - rows - 2 in
  fill display ~left ~top ~rows;
  match t with
  | Breakers { lamps; side } -> draw_breakers display ~left ~top ~lamps ~side
  | Panel wiring -> draw_panel display ~left ~top wiring
;;
