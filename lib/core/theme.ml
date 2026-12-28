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
         wall_top = rgb 50 62 68;
         wall_face = rgb 40 50 56;
         wall_edge = rgb 206 218 216;
         stripe = rgb 38 142 128
       };
       (* Cold storage *)
       { ground = rgb 150 174 194;
         wall_top = rgb 42 56 74;
         wall_face = rgb 34 46 62;
         wall_edge = rgb 188 208 224;
         stripe = rgb 44 104 190
       };
       (* Containment *)
       { ground = rgb 164 166 160;
         wall_top = rgb 62 58 50;
         wall_face = rgb 50 46 40;
         wall_edge = rgb 200 200 192;
         stripe = rgb 214 154 24
       };
       (* Archives *)
       { ground = rgb 158 156 172;
         wall_top = rgb 56 50 70;
         wall_face = rgb 44 38 58;
         wall_edge = rgb 196 192 210;
         stripe = rgb 120 74 178
       }
    :]
  ;;
end

(** Every floor has its own theme. *)
let of_floor floor = Iarray.get themes (floor mod Iarray.length themes)
