(* Writes an OCaml module with the content of files:

   embed.exe <path on the server>=<compressed file>... <picture>... *)

let content file = In_channel.with_open_bin file In_channel.input_all

let () =
  print_endline "type file = { content : string; is_compressed : bool }\n\nlet files =\n  [";
  Array.iteri
    (fun i arg ->
      let write path file ~is_compressed =
        Printf.printf "    (%S, { content = %S; is_compressed = %B });\n" path (content file)
          is_compressed
      in
      if i > 0
      then (
        match String.split_on_char '=' arg with
        | [ path; file ] -> write path file ~is_compressed:true
        | [ picture ] -> write ("/art/" ^ Filename.basename picture) picture ~is_compressed:false
        | _ -> failwith ("not a path and a file: " ^ arg)))
    Sys.argv;
  print_endline "  ]"
;;
