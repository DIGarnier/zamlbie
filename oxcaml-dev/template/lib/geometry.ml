(** Some of the control over memory that OxCaml adds:

    - [float#] is a float stored in place rather than behind a pointer;
    - [stack_] allocates on the stack, which costs the garbage collector nothing, and
      [@ local] marks an argument that the function promises not to keep;
    - [let mutable] is a variable that needs no [ref];
    - [[@zero_alloc]] makes the compiler refuse a function that may allocate on the
      heap. *)

module Float_u = Stdlib_upstream_compatible.Float_u

type point =
  { x : float#;
    y : float#
  }

let point x y = { x = Float_u.of_float x; y = Float_u.of_float y }

let[@zero_alloc] distance (a @ local) (b @ local) =
  let dx = Float_u.sub a.x b.x
  and dy = Float_u.sub a.y b.y in
  Float_u.sqrt (Float_u.add (Float_u.mul dx dx) (Float_u.mul dy dy))
;;

(** The length of a path going through all the points, in order. *)
let[@zero_alloc] path_length points =
  let mutable length = #0. in
  for i = 1 to Array.length points - 1 do
    length <- Float_u.add length (distance points.(i - 1) points.(i))
  done;
  length
;;

let[@zero_alloc] distance_to_origin point =
  let origin = stack_ { x = #0.; y = #0. } in
  (* [origin] must live until [distance] returns, so this can't be a tail call. *)
  distance origin point [@nontail]
;;
