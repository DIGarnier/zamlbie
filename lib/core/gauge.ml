(** The needle, in a terminal. *)

open struct
  let width = 40
  let steel = Color.rgb ~r:26 ~g:36 ~b:38
  let light = Color.rgb ~r:250 ~g:206 ~b:70
  let green = Color.rgb ~r:110 ~g:220 ~b:130
  let red = Color.rgb ~r:210 ~g:40 ~b:40
  let pale = Color.rgb ~r:235 ~g:245 ~b:240
  let dark = Color.rgb ~r:4 ~g:7 ~b:10
end

(** Draws it in the middle of a row, over what is there. *)
let draw display ~y (zone, share, (outcome : Needle.Dial.outcome)) =
  let start, stop = Needle.ends zone in
  let left = (Display.columns display - width) / 2 in
  let at = Int.min (width - 1) (Float.to_int (share *. float width)) in
  for i = 0 to width - 1 do
    let middle = (float i +. 0.5) /. float width in
    let paper =
      if i = at
      then (match outcome with Moving | Hit -> pale | Missed -> red)
      else if middle >= start && middle < stop
      then (match outcome with Moving -> light | Hit -> green | Missed -> red)
      else steel
    in
    Display.text display ~x:(left + i) ~y (Bold { ink = dark; paper }) " "
  done
;;
