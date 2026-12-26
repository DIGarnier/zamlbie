(* What the client sends must make any terminal show what it wants, whatever was there. *)

open Zamlbie

let check what ok = if not ok then failwith what
let rng = Random.State.make [| 31 |]
let int bound = Random.State.int rng bound

(* A terminal that only knows what the client may use, and refuses the rest. What it shows is
   kept as in a terminal: a letter, and how it is written. *)
module Terminal = struct
  type color =
    | Default
    | Rgb of int * int * int

  type cell =
    { letter : int;
      ink : color;
      paper : color;
      bold : bool
    }

  type t =
    { columns : int;
      rows : int;
      cells : cell array;
      mutable x : int;
      mutable y : int;
      mutable ink : color;
      mutable paper : color;
      mutable bold : bool;
      mutable is_updating : bool
    }

  (* It starts with anything. *)
  let create ~columns ~rows =
    let cells =
      Array.init (columns * rows) (fun _ ->
        { letter = 33 + int 90; ink = Rgb (int 256, 0, 0); paper = Default; bold = int 2 = 0 })
    in
    { columns; rows; cells; x = 0; y = 0;
      ink = Rgb (1, 2, 3); paper = Rgb (4, 5, 6); bold = true; is_updating = false }
  ;;

  let rec set_style t = function
    | [] -> ()
    | 0 :: rest ->
      t.ink <- Default;
      t.paper <- Default;
      t.bold <- false;
      set_style t rest
    | 1 :: rest ->
      t.bold <- true;
      set_style t rest
    | 38 :: 2 :: r :: g :: b :: rest ->
      t.ink <- Rgb (r, g, b);
      set_style t rest
    | 48 :: 2 :: r :: g :: b :: rest ->
      t.paper <- Rgb (r, g, b);
      set_style t rest
    | n :: _ -> failwith (Printf.sprintf "unknown style %d" n)
  ;;

  let escape t parameters final =
    let numbers () = List.map int_of_string (String.split_on_char ';' parameters) in
    match (final, parameters) with
    | 'h', "?2026" ->
      check "one update at a time" (not t.is_updating);
      t.is_updating <- true
    | 'l', "?2026" ->
      check "ends an update" t.is_updating;
      t.is_updating <- false
    | 'm', _ -> set_style t (numbers ())
    | 'H', _ ->
      (match numbers () with
       | [ row; column ] ->
         check "goes inside" (row >= 1 && row <= t.rows && column >= 1 && column <= t.columns);
         t.y <- row - 1;
         t.x <- column - 1
       | _ -> failwith "unknown move")
    | _ -> failwith (Printf.sprintf "unknown escape %S %C" parameters final)
  ;;

  let feed t text =
    let length = String.length text in
    let rec go i =
      if i < length
      then
        if text.[i] = '\x1b'
        then (
          check "a whole escape" (i + 2 < length && text.[i + 1] = '[');
          let rec find j =
            check "an escape in one part" (j < length);
            match text.[j] with
            | '0' .. '9' | ';' | '?' -> find (j + 1)
            | _ -> j
          in
          let final = find (i + 2) in
          escape t (String.sub text (i + 2) (final - i - 2)) text.[final];
          go (final + 1))
        else (
          let decoded = String.get_utf_8_uchar text i in
          check "UTF-8 in one part" (Uchar.utf_decode_is_valid decoded);
          let letter = Uchar.to_int (Uchar.utf_decode_uchar decoded) in
          check "no control characters" (letter >= 32 && letter <> 127);
          check "changes are shown at once" t.is_updating;
          (* Terminals don't agree on what happens after the last column. *)
          check "inside" (t.x < t.columns);
          t.cells.((t.y * t.columns) + t.x)
          <- { letter; ink = t.ink; paper = t.paper; bold = t.bold };
          t.x <- t.x + 1;
          go (i + Uchar.utf_decode_length decoded))
    in
    go 0
  ;;

  (* The quarters of a letter that have the colour of the ink. *)
  let quarters = function
    | 0x20 -> Some [| false; false; false; false |]
    | 0x2580 -> Some [| true; true; false; false |]
    | 0x2584 -> Some [| false; false; true; true |]
    | 0x2588 -> Some [| true; true; true; true |]
    | 0x258c -> Some [| true; false; true; false |]
    | 0x2590 -> Some [| false; true; false; true |]
    | 0x2596 -> Some [| false; false; true; false |]
    | 0x2597 -> Some [| false; false; false; true |]
    | 0x2598 -> Some [| true; false; false; false |]
    | 0x2599 -> Some [| true; false; true; true |]
    | 0x259a -> Some [| true; false; false; true |]
    | 0x259b -> Some [| true; true; true; false |]
    | 0x259c -> Some [| true; true; false; true |]
    | 0x259d -> Some [| false; true; false; false |]
    | 0x259e -> Some [| false; true; true; false |]
    | 0x259f -> Some [| false; true; true; true |]
    | _ -> None
  ;;

  let shows t ~x ~y character =
    let { letter; ink; paper; bold } = t.cells.((y * t.columns) + x) in
    let rgb color = Rgb (Color.red color, Color.green color, Color.blue color) in
    let module C = Display.Character in
    let is_letter () =
      let last = C.last_byte character ~inverse:false in
      let expected = C.first_bytes character ^ String.make 1 last in
      let buffer = Buffer.create 4 in
      Buffer.add_utf_8_uchar buffer (Uchar.of_int letter);
      Buffer.contents buffer = expected
    in
    match C.style character with
    | `Plain -> is_letter () && ink = Default && paper = Default && not bold
    | `Bold ->
      is_letter ()
      && bold
      && paper = rgb (C.paper character)
      && (C.is_space character || ink = rgb (C.ink character))
    | `Normal ->
      (not bold)
      &&
      (match quarters letter with
       | None -> false
       | Some quarters ->
         Array.for_all
           Fun.id
           (Array.mapi
              (fun i is_ink -> rgb (C.quarter character i) = if is_ink then ink else paper)
              quarters))
  ;;
end

let random_color () = Color.rgb ~r:(int 256) ~g:(int 256) ~b:(int 256)

(* Few colours, so that neighbours often share them. *)
let random_character ~colors =
  let color () = colors.(int (Array.length colors)) in
  let style =
    if int 2 = 0
    then Display.Plain
    else Bold { ink = color (); paper = color () }
  in
  match int 8 with
  | 0 -> Display.Character.blank
  | 1 -> Display.Character.of_uchar style (Uchar.of_int (int 0x250))
  | 2 -> Display.Character.of_uchar style (Uchar.of_int (0x2190 + int 16))
  | _ -> Display.Character.of_quarters (color ()) (color ()) (color ()) (color ())
;;

let update writer display ~f =
  let count = ref 0 in
  Display.Writer.update writer display ~send:(fun part ->
    incr count;
    check "never an empty part" (not (Cstruct.is_empty part));
    f (Cstruct.to_string part));
  !count
;;

let test_writer () =
  let display = Display.create ()
  and several_parts = ref 0 in
  for _ = 1 to 150 do
    let writer = Display.Writer.create () in
    let columns = int 100
    and rows = int 40 in
    let terminal = ref (Terminal.create ~columns ~rows) in
    let colors = Array.init (1 + int 40) (fun _ -> random_color ()) in
    Display.clear display ~columns ~rows;
    for _ = 1 to 10 do
      let columns = Display.columns display
      and rows = Display.rows display in
      (match int 12 with
       | 0 ->
         (* Another program wrote over it. *)
         Display.Writer.forget writer;
         terminal := Terminal.create ~columns ~rows
       | 1 ->
         let columns = int 100
         and rows = int 40 in
         Display.clear display ~columns ~rows;
         terminal := Terminal.create ~columns ~rows
       | _ -> ());
      let columns = Display.columns display
      and rows = Display.rows display in
      for _ = 1 to int 3 * int (1 + (columns * rows)) do
        (* Some are outside. *)
        let x = int (columns + 4) - 2
        and y = int (rows + 4) - 2 in
        Display.set display ~x ~y (random_character ~colors)
      done;
      if update writer display ~f:(Terminal.feed !terminal) > 1 then incr several_parts;
      check "the update is over" (not !terminal.is_updating);
      for y = 0 to rows - 1 do
        for x = 0 to columns - 1 do
          check
            "the terminal shows it"
            (Terminal.shows !terminal ~x ~y (Display.get display ~x ~y))
        done
      done;
      check "nothing to send again" (update writer display ~f:ignore = 0)
    done
  done;
  check "some were large" (!several_parts > 50)
;;

(* As close as two colours can be to the four that are asked for. *)
let test_quarters () =
  for _ = 1 to 20_000 do
    let spread = 1 + int 255 in
    let color () = Color.rgb ~r:(int spread) ~g:(int spread) ~b:(int spread) in
    let some = Array.init (1 + int 4) (fun _ -> color ()) in
    let wanted = Array.init 4 (fun _ -> some.(int (Array.length some))) in
    let character =
      Display.Character.of_quarters wanted.(0) wanted.(1) wanted.(2) wanted.(3)
    in
    let shown = Array.init 4 (Display.Character.quarter character) in
    let kinds = List.sort_uniq compare (Array.to_list (Array.map Color.to_bits wanted)) in
    if List.length kinds <= 2 then check "two colours are exact" (shown = wanted);
    let error shown =
      Array.fold_left ( + ) 0 (Array.map2 Color.distance wanted shown)
    in
    let mean channel group =
      let sum = List.fold_left (fun sum i -> sum + channel wanted.(i)) 0 group in
      let count = Int.max 1 (List.length group) in
      (sum + (count / 2)) / count
    in
    (* All the ways to split them. *)
    for split = 0 to 7 do
      let is_first i = (split lsr i) land 1 = 0 in
      let first, others = List.partition is_first [ 0; 1; 2; 3 ] in
      let color group =
        Color.rgb ~r:(mean Color.red group) ~g:(mean Color.green group) ~b:(mean Color.blue group)
      in
      let other = Array.init 4 (fun i -> color (if is_first i then first else others)) in
      (* Means are rounded. *)
      check "the best split" (error shown <= error other + 12)
    done
  done
;;

let test_text () =
  let display = Display.create () in
  Display.clear display ~columns:9 ~rows:2;
  let line y =
    String.concat
      ""
      (List.init 9 (fun x ->
         let character = Display.get display ~x ~y in
         Display.Character.(
           first_bytes character ^ String.make 1 (last_byte character ~inverse:false))))
  in
  check "empty" (line 0 = "         ");
  Display.text display ~x:5 ~y:0 Plain "hello";
  Display.text display ~x:(-2) ~y:0 Plain "hey";
  Display.text display ~x:0 ~y:7 Plain "hey";
  check "cut" (line 0 = "y    hell" && line 1 = "         ");
  Display.centered display ~y:1 Plain "↗ é\x1b\xff";
  check "arrows, and nothing dangerous" (line 1 = "  ↗ ???  ");
  Display.clear display ~columns:9 ~rows:1;
  check "clear" (line 0 = "         " && Display.rows display = 1)
;;

let () =
  test_writer ();
  test_quarters ();
  test_text ();
  print_endline "display: all checks passed"
;;
