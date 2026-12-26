(** Remembers what the terminal shows, to only write what is different. *)

include (struct
  type style =
    [ `Plain
    | `Bold
    | `Normal
    | `Unknown
    ]

  (* Not a column, nor the bits of a colour. *)
  let unknown = -1

  type t =
    { mutable columns : int;
      mutable rows : int;
      mutable shown : Display.Character.t array;
      buffer : Cstruct.t;
      mutable length : int;
      (* The colours and style the terminal writes with. *)
      mutable ink : int;
      mutable paper : int;
      mutable style : style
    }

  (* Most changes fit in one part. *)
  let size_of_part = 16_384

  let create () =
    { columns = 0;
      rows = 0;
      shown = [||];
      buffer = Cstruct.create size_of_part;
      length = 0;
      ink = unknown;
      paper = unknown;
      style = `Unknown
    }
  ;;

  let forget t = Array.fill t.shown 0 (Array.length t.shown) Display.Character.unknown

  (* A character needs less than this, with a move and all its colours. *)
  let most_bytes = 64

  let resize t ~columns ~rows =
    t.columns <- columns;
    t.rows <- rows;
    t.shown <- Array.make (columns * rows) Display.Character.unknown
  ;;

  let[@inline] add_char t char =
    Bigarray.Array1.set t.buffer.buffer t.length char;
    t.length <- t.length + 1
  ;;

  let[@zero_alloc] add_string t string =
    for i = 0 to String.length string - 1 do
      add_char t (String.unsafe_get string i)
    done
  ;;

  let[@zero_alloc] rec add_number t n =
    if n >= 10 then add_number t (n / 10);
    add_char t (Char.unsafe_chr (Char.code '0' + (n mod 10)))
  ;;

  let[@zero_alloc] add_color t color =
    add_number t (Color.red color);
    add_char t ';';
    add_number t (Color.green color);
    add_char t ';';
    add_number t (Color.blue color)
  ;;

  let[@zero_alloc] go_to t ~x ~y =
    add_string t "\x1b[";
    add_number t (y + 1);
    add_char t ';';
    add_number t (x + 1);
    add_char t 'H'
  ;;

  let[@zero_alloc] use_style t style =
    if t.style <> style
    then (
      add_string
        t
        (match style with
         | `Bold -> "\x1b[0;1m"
         | `Plain | `Normal | `Unknown -> "\x1b[0m");
      t.style <- style;
      t.ink <- unknown;
      t.paper <- unknown)
  ;;

  (* Only the colours that are not already in use. *)
  let[@zero_alloc] use_colors t ~ink ~paper =
    let new_ink = ink <> t.ink && ink <> unknown
    and new_paper = paper <> t.paper in
    if new_ink || new_paper
    then (
      add_string t "\x1b[";
      if new_ink
      then (
        add_string t "38;2;";
        add_color t (Color.of_bits ink);
        t.ink <- ink);
      if new_ink && new_paper then add_char t ';';
      if new_paper
      then (
        add_string t "48;2;";
        add_color t (Color.of_bits paper);
        t.paper <- paper);
      add_char t 'm')
  ;;

  let[@zero_alloc] add_character t character =
    let ink = Color.to_bits (Display.Character.ink character)
    and paper = Color.to_bits (Display.Character.paper character) in
    let style = Display.Character.style character in
    use_style t (style :> style);
    let inverse =
      Display.Character.has_inverse character
      && (ink = t.paper || (paper = t.ink && paper <> t.paper))
    in
    (match style with
     | `Plain -> ()
     | `Bold | `Normal ->
       if inverse
       then use_colors t ~ink:paper ~paper:ink
       else if Display.Character.is_space character
       then use_colors t ~ink:unknown ~paper
       else use_colors t ~ink ~paper);
    add_string t (Display.Character.first_bytes character);
    add_char t (Display.Character.last_byte character ~inverse)
  ;;

  let flush t (send @ local) =
    if t.length > 0 then send (Cstruct.sub t.buffer 0 t.length);
    t.length <- 0
  ;;

  let update t display ~send =
    if Display.columns display <> t.columns || Display.rows display <> t.rows
    then resize t ~columns:(Display.columns display) ~rows:(Display.rows display);
    t.style <- `Unknown;
    let changed = ref false in
    for y = 0 to t.rows - 1 do
      (* The column where the terminal would write, if it is in this row. *)
      let column = ref unknown in
      for x = 0 to t.columns - 1 do
        let character = Display.get display ~x ~y
        and i = (y * t.columns) + x in
        if not (Display.Character.equal character t.shown.(i))
        then (
          (* The terminal shows it all at once if it can. *)
          if not !changed then add_string t "\x1b[?2026h";
          changed := true;
          if t.length > size_of_part - most_bytes then flush t send;
          if !column <> x then go_to t ~x ~y;
          add_character t character;
          t.shown.(i) <- character;
          column := x + 1)
      done
    done;
    if !changed
    then (
      if t.length > size_of_part - most_bytes then flush t send;
      add_string t "\x1b[0m\x1b[?2026l";
      flush t send)
  ;;
end :
sig
  type t

  val create : unit -> t

  (** When something else may have changed what the terminal shows. *)
  val forget : t -> unit

  (** Sends what it takes for the terminal to show this, in as few parts as possible, and
      nothing at all if it already does. A part is only valid until [send] returns. *)
  val update : t -> Display.t -> send:(Cstruct.t -> unit) @ local -> unit
end)
