open Workarea

let () =
  let near a b = Float.abs (Geometry.Float_u.to_float a -. b) < 1e-9 in
  assert (near (Geometry.distance_to_origin (Geometry.point 3. 4.)) 5.);
  let square = Geometry.[| point 0. 0.; point 1. 0.; point 1. 1.; point 0. 1. |] in
  assert (near (Geometry.path_length square) 3.);
  Parallel_scheduler.with_parallel (fun parallel ->
    assert (Fibonacci.compute parallel 25 = 75_025));
  print_endline "All tests pass."
;;
