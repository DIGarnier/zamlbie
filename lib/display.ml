(** What a terminal shows, and how to change it with as few bytes as possible. *)

type style =
  | Plain  (** As the terminal writes by default. *)
  | Bold of
      { ink : Color.t;
        paper : Color.t
      }

(** One character of a terminal. Its shape, its two colours and its style fit in 58 bits, so
    that a screen is an array of whole numbers, and to see if a character changed is to
    compare two of them. *)
module Character : sig
  @@ portable
  type t : immediate

  (** What the terminal shows before anything is written. *)
  val blank : t

  (** Not any character, and so different from all of them. *)
  val unknown : t

  val equal : t -> t -> bool [@@zero_alloc]

  (** Shows four colours: up left, up right, down left and down right. As a character has
      only two, those that are the closest are mixed. *)
  val of_quarters : Color.t -> Color.t -> Color.t -> Color.t -> t
  [@@zero_alloc]

  (** Printable ASCII and arrows. Others are replaced. *)
  val of_uchar : style -> Uchar.t -> t

  (** What it shows in a quarter, from 0 for the first of the above. *)
  val quarter : t -> int -> Color.t
  [@@zero_alloc]

  val style : t -> [ `Plain | `Bold | `Normal ] [@@zero_alloc]
  val ink : t -> Color.t [@@zero_alloc]
  val paper : t -> Color.t [@@zero_alloc]

  (** Whether it can also be drawn with its colours exchanged. *)
  val has_inverse : t -> bool
  [@@zero_alloc]

  (** Whether nothing in it has the colour of the ink. *)
  val is_space : t -> bool
  [@@zero_alloc]

  (** What to send to draw it, in UTF-8: the first bytes, if any, then the last one. *)
  val first_bytes : t -> string
  [@@zero_alloc]

  val last_byte : t -> inverse:bool -> char [@@zero_alloc]
end = struct
  type t = int

  (* From the lowest: 24 bits for the paper, 24 for the ink, 8 for the shape, then one for
     bold text and one for the colours of the terminal. *)
  let[@inline] make ~shape ~ink ~paper =
    (shape lsl 48) lor (Color.to_bits ink lsl 24) lor Color.to_bits paper
  ;;

  let bold = 1 lsl 56
  let plain = 1 lsl 57
  let[@inline] shape t = (t lsr 48) land 0xff
  let[@inline] ink t = Color.of_bits (t lsr 24)
  let[@inline] paper t = Color.of_bits t
  let[@inline] equal (a : t) b = a = b

  (* Shapes below 16 are made of quarters: one bit for each that has the colour of the ink.
     Then there are 16 for arrows, and the others are ASCII. *)
  let all_quarters = 15
  let first_arrow = 16
  let arrows = 0x2190
  let space = Char.code ' '
  let[@inline] has_inverse t = shape t <= all_quarters
  let[@inline] is_space t = shape t = space
  let blank = plain lor make ~shape:space ~ink:Color.black ~paper:Color.black
  let unknown = -1

  let[@inline] style t =
    if t land plain <> 0 then `Plain else if t land bold <> 0 then `Bold else `Normal
  ;;

  (* The mean colour of the quarters that are in [shape]. *)
  let[@zero_alloc] mean ~shape a b c d =
    let[@inline] weight quarter = (shape lsr quarter) land 1 in
    let a' = weight 0
    and b' = weight 1
    and c' = weight 2
    and d' = weight 3 in
    let count = a' + b' + c' + d' in
    let[@inline] between a b c d =
      ((a * a') + (b * b') + (c * c') + (d * d') + (count / 2)) / count
    in
    let open Color in
    rgb
      ~r:(between (red a) (red b) (red c) (red d))
      ~g:(between (green a) (green b) (green c) (green d))
      ~b:(between (blue a) (blue b) (blue c) (blue d))
  ;;

  (* How to split four colours in two groups, for those in each to be as close as possible.
     The sum of the distances to the mean of a group is the sum of the distances between all
     its pairs, over its size: here it is all 12 times too large. *)
  let[@zero_alloc] best_shape a b c d =
    let ab = Color.distance a b
    and ac = Color.distance a c
    and ad = Color.distance a d
    and bc = Color.distance b c
    and bd = Color.distance b d
    and cd = Color.distance c d in
    let best = ref (6 * (ab + cd))
    and shape = ref 0b0011 in
    let[@inline] try_ error shape' =
      if error < !best
      then (
        best := error;
        shape := shape')
    in
    try_ (6 * (ac + bd)) 0b0101;
    try_ (6 * (bc + ad)) 0b0110;
    try_ (4 * (bc + bd + cd)) 0b0001;
    try_ (4 * (ac + ad + cd)) 0b0010;
    try_ (4 * (ab + ad + bd)) 0b0100;
    try_ (4 * (ab + ac + bc)) 0b0111;
    !shape
  ;;

  let[@zero_alloc] of_quarters a b c d =
    let[@inline] ( = ) a b = Color.equal a b in
    if a = b && c = d
    then
      if a = c
      then make ~shape:space ~ink:Color.black ~paper:a
      else make ~shape:0b0011 ~ink:a ~paper:c
    else (
      let shape = best_shape a b c d in
      make
        ~shape
        ~ink:(mean ~shape a b c d)
        ~paper:(mean ~shape:(all_quarters - shape) a b c d))
  ;;

  let of_uchar style uchar =
    let code = Uchar.to_int uchar in
    let shape =
      if code >= space && code <= Char.code '~'
      then code
      else if code >= arrows && code < arrows + 16
      then code - arrows + first_arrow
      else Char.code '?'
    in
    match style with
    | Plain -> plain lor make ~shape ~ink:Color.black ~paper:Color.black
    | Bold { ink; paper } -> bold lor make ~shape ~ink ~paper
  ;;

  let[@inline] quarter t i =
    let shape = shape t in
    if shape <= all_quarters && (shape lsr i) land 1 = 1 then ink t else paper t
  ;;

  let last_byte_of_quarters = "\x80\x98\x9d\x80\x96\x8c\x9e\x9b\x97\x9a\x90\x9c\x84\x99\x9f\x88"

  let[@inline] first_bytes t =
    let shape = shape t in
    if shape <= all_quarters
    then "\xe2\x96"
    else if shape < space
    then "\xe2\x86"
    else ""
  ;;

  let[@inline] last_byte t ~inverse =
    let shape = shape t in
    if shape <= all_quarters
    then String.get last_byte_of_quarters (if inverse then all_quarters - shape else shape)
    else if shape < space
    then Char.unsafe_chr (0x90 + shape - first_arrow)
    else Char.unsafe_chr shape
  ;;
end

include (struct
  type t =
    { mutable columns : int;
      mutable rows : int;
      (* Row by row. It can be larger than what is in use. *)
      mutable characters : Character.t array
    }

  let create () = { columns = 0; rows = 0; characters = [||] }

  let clear t ~columns ~rows =
    t.columns <- Int.max 0 columns;
    t.rows <- Int.max 0 rows;
    let size = t.columns * t.rows in
    if Array.length t.characters < size
    then t.characters <- Array.make size Character.blank
    else Array.fill t.characters 0 size Character.blank
  ;;

  let columns t = t.columns
  let rows t = t.rows
  let[@inline] get t ~x ~y = t.characters.((y * t.columns) + x)

  let[@inline] set t ~x ~y character =
    if x >= 0 && x < t.columns && y >= 0 && y < t.rows
    then t.characters.((y * t.columns) + x) <- character
  ;;

  let text t ~x ~y style text =
    let rec go i x =
      if i < String.length text
      then (
        let decoded = String.get_utf_8_uchar text i in
        set t ~x ~y (Character.of_uchar style (Uchar.utf_decode_uchar decoded));
        go (i + Uchar.utf_decode_length decoded) (x + 1))
    in
    go 0 x
  ;;

  let width text =
    let rec go i n =
      if i >= String.length text
      then n
      else go (i + Uchar.utf_decode_length (String.get_utf_8_uchar text i)) (n + 1)
    in
    go 0 0
  ;;

  let centered t ~y style line = text t ~x:((t.columns - width line) / 2) ~y style line
end :
sig
  type t

  (** Empty. It can be used over and over, and only grows for a larger terminal. *)
  val create : unit -> t

  (** Starts again with so many blank characters. *)
  val clear : t -> columns:int -> rows:int -> unit

  val columns : t -> int [@@zero_alloc]
  val rows : t -> int [@@zero_alloc]
  val get : t -> x:int -> y:int -> Character.t [@@zero_alloc]

  (** Does nothing outside. *)
  val set : t -> x:int -> y:int -> Character.t -> unit
  [@@zero_alloc]

  (** Writes a line from there, without what doesn't fit. *)
  val text : t -> x:int -> y:int -> style -> string -> unit

  (** The same in the middle of the row [y]. *)
  val centered : t -> y:int -> style -> string -> unit
end)

(** Remembers what the terminal shows, to only write what is different. *)
module Writer : sig
  type display := t
  type t

  val create : unit -> t

  (** When something else may have changed what the terminal shows. *)
  val forget : t -> unit

  (** Sends what it takes for the terminal to show this, in as few parts as possible, and
      nothing at all if it already does. A part is only valid until [send] returns. *)
  val update : t -> display -> send:(Cstruct.t -> unit) @ local -> unit
end = struct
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
      mutable shown : Character.t array;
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

  let forget t = Array.fill t.shown 0 (Array.length t.shown) Character.unknown

  (* A character needs less than this, with a move and all its colours. *)
  let most_bytes = 64

  let resize t ~columns ~rows =
    t.columns <- columns;
    t.rows <- rows;
    t.shown <- Array.make (columns * rows) Character.unknown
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
    let ink = Color.to_bits (Character.ink character)
    and paper = Color.to_bits (Character.paper character) in
    let style = Character.style character in
    use_style t (style :> style);
    let inverse =
      Character.has_inverse character
      && (ink = t.paper || (paper = t.ink && paper <> t.paper))
    in
    (match style with
     | `Plain -> ()
     | `Bold | `Normal ->
       if inverse
       then use_colors t ~ink:paper ~paper:ink
       else if Character.is_space character
       then use_colors t ~ink:unknown ~paper
       else use_colors t ~ink ~paper);
    add_string t (Character.first_bytes character);
    add_char t (Character.last_byte character ~inverse)
  ;;

  let flush t (send @ local) =
    if t.length > 0 then send (Cstruct.sub t.buffer 0 t.length);
    t.length <- 0
  ;;

  let update t display ~send =
    if columns display <> t.columns || rows display <> t.rows
    then resize t ~columns:(columns display) ~rows:(rows display);
    t.style <- `Unknown;
    let changed = ref false in
    for y = 0 to t.rows - 1 do
      (* The column where the terminal would write, if it is in this row. *)
      let column = ref unknown in
      for x = 0 to t.columns - 1 do
        let character = get display ~x ~y
        and i = (y * t.columns) + x in
        if not (Character.equal character t.shown.(i))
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
end
