(** Lines for whoever runs the server, who only has these to know what happened. They name
    games and players by their numbers, and never tell who or where someone is.

    A log that can't be written, such as on a full disk, must not stop the server. *)

open struct
  (* All at once and without a channel: lines of several domains don't mix, and there is no
     lock that a signal could come in the middle of. *)
  let print_line descriptor line =
    let line = line ^ "\n" in
    try ignore (Unix.write_substring descriptor line 0 (String.length line) : int) with
    | Unix.Unix_error _ -> ()
  ;;
end

let info fmt = Printf.ksprintf (print_line Unix.stdout) fmt
let error fmt = Printf.ksprintf (print_line Unix.stderr) fmt

(** Reports an exception that must not go further. *)
let crash what exn = error "%s error: %s" what (Printexc.to_string exn)
