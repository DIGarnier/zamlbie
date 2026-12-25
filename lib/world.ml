open Notty

open struct
  let solid color : image = I.uchar A.(bg color) (Uchar.of_char ' ') 1 1

  let symbol ~foreground ~background ~char_of_int : image =
    I.uchar A.(fg foreground ++ bg background) (Uchar.of_int char_of_int) 1 1
  ;;

  let stairs_up foreground background : image =
    symbol ~foreground ~background ~char_of_int:0x2B06
  ;;

  let stairs_down foreground background : image =
    symbol ~foreground ~background ~char_of_int:0x2B07
  ;;

  let scale_channel channel scale =
    let c = float_of_int channel in
    int_of_float (c *. scale)
  ;;

  let notty_color_of_rgb ?alpha (rgb : Theme.rgb) =
    match alpha with
    | None -> Notty.A.rgb_888 ~r:rgb.r ~g:rgb.g ~b:rgb.b
    | Some alpha ->
      let a = Base.Float.clamp_exn alpha ~min:0.0 ~max:1.0 in
      Notty.A.rgb_888
        ~r:(scale_channel rgb.r a)
        ~g:(scale_channel rgb.g a)
        ~b:(scale_channel rgb.b a)
  ;;
end

let render_fog (theme : Theme.theme) ~alpha = solid (notty_color_of_rgb theme.fog ~alpha)

let render_tile (theme : Theme.theme) (tile : View.tile) =
  let color rgb = notty_color_of_rgb rgb in
  match tile with
  | Human -> solid (color theme.human)
  | Zombie -> solid (color theme.zombie)
  | Wall -> solid (color theme.wall)
  | Glass -> solid (color theme.glass)
  | Floor -> solid (color theme.background)
  | Stairs_up -> stairs_up (color theme.stair_up) (color theme.background)
  | Stairs_down -> stairs_down (color theme.stair_down) (color theme.background)
;;
