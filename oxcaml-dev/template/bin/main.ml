open Workarea

let () =
  let points = Array.init 1_000 (fun i -> Geometry.point (Float.of_int i) 1.) in
  let length = Geometry.Float_u.to_float (Geometry.path_length points) in
  Printf.printf "Hello from OxCaml %s! The path is %.1f long.\n" Sys.ocaml_version length;
  let fibonacci =
    Parallel_scheduler.with_parallel (fun parallel -> Fibonacci.compute parallel 35)
  in
  Printf.printf "Computed on several cores: %d\n" fibonacci
;;
