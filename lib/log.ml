(** Lines for whoever runs the server. A log that can't be written, such as on a full disk,
    must not stop it. *)

open struct
  let print_line channel line =
    try Printf.fprintf channel "%s\n%!" line with
    | Sys_error _ -> ()
  ;;
end

let info fmt = Printf.ksprintf (print_line stdout) fmt
let error fmt = Printf.ksprintf (print_line stderr) fmt

(** Reports an exception that must not go further. *)
let crash what exn = error "%s error: %s" what (Printexc.to_string exn)
