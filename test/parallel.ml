(* Runs tests at the same time, each in a process of its own: they start from the same state,
   random numbers included, so that they don't depend on each other. *)

(* Those named on the command line, or else all of them. Says how long each took if TIMES is
   set. *)
let run name tests =
  let is_wanted (test, _) = Array.length Sys.argv = 1 || Array.mem test Sys.argv in
  let start (test, f) =
    match Unix.fork () with
    | 0 ->
      (* Some tests, in other programs, count on the clock: these can wait. *)
      ignore (Unix.nice 5 : int);
      let started = Unix.gettimeofday () in
      (try f () with
       | exn ->
         Printf.eprintf "%s: %s: %s\n%!" name test (Printexc.to_string exn);
         exit 1);
      if Sys.getenv_opt "TIMES" <> None
      then Printf.printf "%s: %5.2f s %s\n%!" name (Unix.gettimeofday () -. started) test;
      exit 0
    | _ -> ()
  in
  let wait ok = ok && snd (Unix.wait ()) = Unix.WEXITED 0 in
  let rec go tests ~running ok =
    match tests with
    | test :: tests when running < Domain.recommended_domain_count () ->
      start test;
      go tests ~running:(running + 1) ok
    | _ when running > 0 -> go tests ~running:(running - 1) (wait ok)
    | _ -> ok
  in
  if not (go (List.filter is_wanted tests) ~running:0 true) then exit 1;
  Printf.printf "%s: all checks passed\n" name
;;
