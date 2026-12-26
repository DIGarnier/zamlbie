(* Writes an OCaml module with the content of files: embed.exe <path on the server>=<file>... *)

let content file = In_channel.with_open_bin file In_channel.input_all

let () =
  print_endline "let files =\n  [";
  Array.iteri
    (fun i arg ->
      if i > 0
      then (
        match String.split_on_char '=' arg with
        | [ path; file ] -> Printf.printf "    (%S, %S);\n" path (content file)
        | _ -> failwith ("not a path and a file: " ^ arg)))
    Sys.argv;
  print_endline "  ]"
;;
