(** The little of WebGL 2 that is needed to draw many small pictures, each with a program that
    runs for every pixel. *)

open Js_of_ocaml

type t = WebGL2.renderingContext Js.t

(** [None] in the browsers that can't. *)
let of_canvas canvas : t option =
  let options = WebGL.defaultContextAttributes in
  options##.alpha := Js._false;
  options##.antialias := Js._false;
  options##.depth := Js._false;
  Js.Opt.to_option (WebGL2.getContextWithAttributes canvas options)
;;

open struct
  let number = Js.number_of_float

  (* Bigarrays and what JavaScript has are the same memory, not copies. *)
  let share_bytes (bytes : Sheet.bytes) =
    Typed_array.(from_genarray Int8_unsigned) (Bigarray.genarray_of_array1 bytes)
  ;;

  let share_floats floats =
    Typed_array.(from_genarray Float32) (Bigarray.genarray_of_array1 floats)
  ;;
end

(** What runs for each corner of a picture, then for each of its pixels. *)
module Program : sig
  type gl := t
  type t

  val create : gl -> corners:string -> pixels:string -> t

  (** What follows is for this one. *)
  val use : t -> unit

  val set_texture : t -> string -> slot:int -> unit
  val set : t -> string -> float -> unit
  val set_pair : t -> string -> float -> float -> unit
  val set_color : t -> string -> Light.t -> unit
end = struct
  type nonrec t =
    { gl : t;
      program : WebGL.program Js.t;
      (* Of any type: the program and those who use it must agree. *)
      locations : (string, unit WebGL.uniformLocation Js.t) Hashtbl.t
    }

  let compile (gl : WebGL2.renderingContext Js.t) kind source =
    let shader = gl##createShader kind in
    gl##shaderSource shader (Js.string ("#version 300 es\n" ^ source));
    gl##compileShader shader;
    shader
  ;;

  let create (gl : WebGL2.renderingContext Js.t) ~corners ~pixels =
    let program = gl##createProgram in
    let corners = compile gl gl##._VERTEX_SHADER_ corners
    and pixels = compile gl gl##._FRAGMENT_SHADER_ pixels in
    gl##attachShader program corners;
    gl##attachShader program pixels;
    gl##linkProgram program;
    let is_right = Js.to_bool (gl##getProgramParameter program gl##._LINK_STATUS_) in
    (* It also fails when the graphics card is being lost. *)
    if (not is_right) && not (Js.to_bool gl##isContextLost)
    then
      failwith
        (String.concat
           "\n"
           (List.map
              Js.to_string
              [ gl##getProgramInfoLog program;
                gl##getShaderInfoLog corners;
                gl##getShaderInfoLog pixels
              ]));
    { gl; program; locations = Hashtbl.create 16 }
  ;;

  let use t = t.gl##useProgram t.program

  let location t name : _ WebGL.uniformLocation Js.t =
    let location =
      match Hashtbl.find_opt t.locations name with
      | Some location -> location
      | None ->
        let location = t.gl##getUniformLocation t.program (Js.string name) in
        Hashtbl.replace t.locations name location;
        location
    in
    Js.Unsafe.coerce location
  ;;

  let set_texture t name ~slot = t.gl##uniform1i (location t name) slot
  let set t name x = t.gl##uniform1f (location t name) (number x)
  let set_pair t name x y = t.gl##uniform2f (location t name) (number x) (number y)

  let set_color t name color =
    let #(r, g, b) = Light.channels color in
    let channel x = number (x /. 255.) in
    t.gl##uniform3f (location t name) (channel r) (channel g) (channel b)
  ;;
end

module Texture : sig
  type gl := t
  type t

  (** How many bytes there are for each pixel. *)
  type format =
    | Four
    | Two

  (** Programs know it by [slot]. A [smooth] one is in between its pixels when read there, and
      one that [repeats] has no end. *)
  val create
    :  gl
    -> slot:int
    -> format
    -> width:int
    -> height:int
    -> smooth:bool
    -> repeats:bool
    -> t

  (** From bytes that are for the whole of it. *)
  val write : t -> Sheet.bytes -> unit

  val write_part : t -> Sheet.bytes -> x:int -> y:int -> width:int -> height:int -> unit

  (** Draws in it instead of on the screen. *)
  val draw_in : t -> (unit -> unit) -> unit
end = struct
  type format =
    | Four
    | Two

  type nonrec t =
    { gl : t;
      slot : int;
      texture : WebGL.texture Js.t;
      frame : WebGL.framebuffer Js.t Lazy.t;
      format : format;
      width : int;
      height : int
    }

  let bind (gl : WebGL2.renderingContext Js.t) ~slot texture =
    gl##activeTexture (gl##._TEXTURE0 + slot);
    gl##bindTexture gl##._TEXTURE_2D_ texture
  ;;

  let create (gl : WebGL2.renderingContext Js.t) ~slot format ~width ~height ~smooth ~repeats =
    let target = gl##._TEXTURE_2D_
    and texture = gl##createTexture in
    bind gl ~slot texture;
    let filter = if smooth then gl##._LINEAR else gl##._NEAREST
    and wrap = if repeats then gl##._REPEAT else gl##._CLAMP_TO_EDGE_ in
    gl##texParameteri target gl##._TEXTURE_MAG_FILTER_ filter;
    gl##texParameteri target gl##._TEXTURE_MIN_FILTER_ filter;
    gl##texParameteri target gl##._TEXTURE_WRAP_S_ wrap;
    gl##texParameteri target gl##._TEXTURE_WRAP_T_ wrap;
    let sized =
      match format with
      | Four -> gl##._RGBA8_
      | Two -> gl##._RG8_
    in
    gl##texStorage2D target 1 sized width height;
    let frame =
      lazy
        (let frame = gl##createFramebuffer in
         gl##bindFramebuffer gl##._FRAMEBUFFER frame;
         gl##framebufferTexture2D
           gl##._FRAMEBUFFER
           gl##._COLOR_ATTACHMENT0_
           target
           texture
           0;
         frame)
    in
    { gl; slot; texture; frame; format; width; height }
  ;;

  let write_part t bytes ~x ~y ~width ~height =
    let gl = t.gl in
    bind gl ~slot:t.slot t.texture;
    gl##pixelStorei gl##._UNPACK_ALIGNMENT_ 1;
    gl##pixelStorei gl##._UNPACK_ROW_LENGTH_ t.width;
    let layout, size =
      match t.format with
      | Four -> (gl##._RGBA, 4)
      | Two -> (gl##._RG_, 2)
    in
    gl##texSubImage2D_withOffset
      gl##._TEXTURE_2D_
      0
      x
      y
      width
      height
      layout
      gl##._UNSIGNED_BYTE_
      (share_bytes bytes)
      (size * ((y * t.width) + x))
  ;;

  let write t bytes = write_part t bytes ~x:0 ~y:0 ~width:t.width ~height:t.height

  let draw_in t draw =
    let gl = t.gl in
    gl##bindFramebuffer gl##._FRAMEBUFFER (Lazy.force t.frame);
    gl##viewport 0 0 t.width t.height;
    draw ();
    gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null
  ;;
end

type numbers = (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t

(** Many pictures to draw at once, one over the other. *)
module Pictures : sig
  type gl := t
  type t

  (** Room for so many, each with some [numbers] for the program to read, in groups. *)
  val create : gl -> numbers:int list -> most:int -> t

  (** What to fill before drawing. *)
  val numbers : t -> numbers

  val draw : t -> count:int -> unit
end = struct
  type nonrec t =
    { gl : t;
      vertices : WebGL2.vertexArrayObject Js.t;
      buffer : WebGL.buffer Js.t;
      numbers : numbers;
      size : int
    }

  let create (gl : WebGL2.renderingContext Js.t) ~numbers ~most =
    let size = List.fold_left ( + ) 0 numbers in
    let vertices = gl##createVertexArray
    and buffer = gl##createBuffer in
    gl##bindVertexArray vertices;
    gl##bindBuffer gl##._ARRAY_BUFFER_ buffer;
    gl##bufferData_create gl##._ARRAY_BUFFER_ (4 * size * most) gl##._DYNAMIC_DRAW_;
    let (_ : int * int) =
      List.fold_left
        (fun (i, before) count ->
          gl##enableVertexAttribArray i;
          gl##vertexAttribPointer i count gl##._FLOAT Js._false (4 * size) (4 * before);
          gl##vertexAttribDivisor i 1;
          (i + 1, before + count))
        (0, 0)
        numbers
    in
    gl##bindVertexArray_ Js.null;
    let numbers = Bigarray.(Array1.create float32 c_layout (size * most)) in
    { gl; vertices; buffer; numbers; size }
  ;;

  let numbers t = t.numbers

  let draw t ~count =
    let gl = t.gl in
    gl##bindBuffer gl##._ARRAY_BUFFER_ t.buffer;
    (* A length of 0 would be for all. *)
    if count > 0
    then
      gl##bufferSubData_withOffset
        gl##._ARRAY_BUFFER_
        0
        (share_floats t.numbers)
        0
        (count * t.size);
    gl##bindVertexArray t.vertices;
    gl##drawArraysInstanced gl##._TRIANGLE_STRIP_ 0 4 count;
    gl##bindVertexArray_ Js.null
  ;;
end

(** A single picture as large as what is drawn in. *)
let draw_everywhere (gl : t) = gl##drawArrays gl##._TRIANGLE_STRIP_ 0 4

let clear (gl : t) ~width ~height color =
  let #(r, g, b) = Light.channels color in
  let channel x = number (x /. 255.) in
  gl##viewport 0 0 width height;
  gl##clearColor (channel r) (channel g) (channel b) (number 1.);
  gl##clear gl##._COLOR_BUFFER_BIT_
;;

(** What is next is on the screen, or what plays its part. *)
let draw_on_screen (gl : t) ~width ~height = gl##viewport 0 0 width height

(** Colours are given already multiplied by their opacity. *)
let let_things_behind_show (gl : t) =
  gl##enable gl##._BLEND;
  gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_
;;

let hide_what_is_behind (gl : t) = gl##disable gl##._BLEND
