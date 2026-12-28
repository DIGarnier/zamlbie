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
    wall_edge : color;
    stripe : color
  }

open struct
  let rgb r g b = { r; g; b }

  let themes : t iarray =
    [: (* Laboratories *)
       { ground = rgb 172 186 186;
         wall_top = rgb 34 44 50;
         wall_face = rgb 74 90 94;
         wall_edge = rgb 206 218 216;
         stripe = rgb 38 142 128
       };
       (* Cold storage *)
       { ground = rgb 150 174 194;
         wall_top = rgb 30 40 54;
         wall_face = rgb 62 82 106;
         wall_edge = rgb 188 208 224;
         stripe = rgb 44 104 190
       };
       (* Containment *)
       { ground = rgb 164 166 160;
         wall_top = rgb 42 40 36;
         wall_face = rgb 86 82 72;
         wall_edge = rgb 200 200 192;
         stripe = rgb 214 154 24
       };
       (* Archives *)
       { ground = rgb 158 156 172;
         wall_top = rgb 38 34 50;
         wall_face = rgb 78 70 96;
         wall_edge = rgb 196 192 210;
         stripe = rgb 120 74 178
       }
    :]
  ;;
end

(** Every floor has its own theme. *)
let of_floor floor = Iarray.get themes (floor mod Iarray.length themes)
