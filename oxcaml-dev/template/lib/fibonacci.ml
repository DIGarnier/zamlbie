(** Work shared between cores. The two functions given to [fork_join2] may run at the same
    time, and the compiler refuses them if they could race: try to make one modify a [ref]
    from outside. *)

let rec sequential n = if n < 2 then n else sequential (n - 1) + sequential (n - 2)

let rec compute parallel n =
  if n < 20
  then sequential n
  else (
    let #(a, b) =
      Parallel.fork_join2
        parallel
        (fun parallel -> compute parallel (n - 1))
        (fun parallel -> compute parallel (n - 2))
    in
    a + b)
;;
