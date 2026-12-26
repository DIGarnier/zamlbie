type color =
  { r : int;
    g : int;
    b : int
  }

(** What a floor of the lab is made of. The stripe runs along the walls, and tells floors
    apart. *)
type t =
  { ground : color;
    wall_top : color;
    wall_face : color;
    stripe : color
  }

open struct
  let rgb r g b = { r; g; b }

  let themes : t iarray =
    [: (* Laboratories *)
       { ground = rgb 172 186 186;
         wall_top = rgb 84 100 106;
         wall_face = rgb 206 218 216;
         stripe = rgb 38 142 128
       };
       (* Cold storage *)
       { ground = rgb 150 174 194;
         wall_top = rgb 74 92 116;
         wall_face = rgb 188 208 224;
         stripe = rgb 44 104 190
       };
       (* Containment *)
       { ground = rgb 164 166 160;
         wall_top = rgb 88 86 80;
         wall_face = rgb 200 200 192;
         stripe = rgb 214 154 24
       };
       (* Archives *)
       { ground = rgb 158 156 172;
         wall_top = rgb 80 76 98;
         wall_face = rgb 196 192 210;
         stripe = rgb 120 74 178
       }
    :]
  ;;
end

(** Every floor has its own theme. *)
let of_floor floor = Iarray.get themes (floor mod Iarray.length themes)
