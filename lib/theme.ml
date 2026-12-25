type color =
  { r : int;
    g : int;
    b : int
  }

(** What a floor of the building is made of. *)
type t =
  { ground : color;
    wall_top : color;
    wall_face : color
  }

open struct
  let rgb r g b = { r; g; b }

  let themes : t iarray =
    [: (* Concrete *)
       { ground = rgb 92 84 88; wall_top = rgb 176 166 160; wall_face = rgb 122 92 84 };
       (* Hospital *)
       { ground = rgb 78 98 100; wall_top = rgb 186 200 196; wall_face = rgb 96 128 128 };
       (* Cellar *)
       { ground = rgb 78 74 100; wall_top = rgb 150 142 184; wall_face = rgb 92 78 134 };
       (* Parquet *)
       { ground = rgb 118 84 58; wall_top = rgb 204 182 148; wall_face = rgb 140 112 88 };
       (* Garden *)
       { ground = rgb 76 92 58; wall_top = rgb 172 168 144; wall_face = rgb 112 104 84 };
       (* Furnace *)
       { ground = rgb 100 66 58; wall_top = rgb 186 140 118; wall_face = rgb 142 66 48 };
       (* Sand *)
       { ground = rgb 128 110 76; wall_top = rgb 216 192 146; wall_face = rgb 158 120 76 };
       (* Ice *)
       { ground = rgb 86 104 124; wall_top = rgb 196 214 228; wall_face = rgb 104 136 170 }
    :]
  ;;
end

(** Every floor has its own theme. *)
let of_floor floor = Iarray.get themes (floor mod Iarray.length themes)
