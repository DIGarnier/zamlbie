(** What the graphics card does for each pixel. It lights cells the way {!Lighting.shine}
    does, and lets what is seen fade into what is remembered. *)

open struct
  let precision = "precision highp float; precision highp int; precision highp sampler2D;\n"

  let sizes =
    Printf.sprintf
      {|
const vec2 CELL = vec2(%d., %d.);
const vec2 SHEET = vec2(%d., %d.);
const int SLOT_HEIGHT = %d;
const int GROUND_HEIGHT = %d;
const int THINGS_HEIGHT = %d;
const float BEHIND = %d.;
const float POINTS = %d.;
const float AROUND = %d.;
const float SIDE = %d.;
const float BRIGHTEST = %.4f;
const float SEE_THROUGH = %.4f;
const float WHOLE = %d.;
|}
      Cells.width
      Cells.height
      Sheet.columns
      Sheet.rows
      Sheet.slot_height
      Sheet.ground_height
      Sheet.things_height
      Sheet.behind
      Lighting.points
      Lighting.around
      Lighting.side
      Lighting.brightest
      Person.see_through
      Sheet.whole
  ;;

  (* Where to read the light at a place, in cells from the corner of the one the player is
     on. *)
  let light_at =
    {|
vec4 light_at(sampler2D lights, vec2 at) {
  return textureLod(lights, ((at - 0.5 + AROUND) * POINTS + 0.5) / SIDE, 0.);
}
|}
  ;;
end

(** What a picture is of. *)
let ground = 0

let things = 1

(** Things that nobody can walk through, see {!Tile.is_solid}. *)
let solid_things = 2

let tracks = 3
let marker = 4
let person = 5

(* Given a corner, places it, and says where to read the picture. *)
let corners =
  precision
  ^ sizes
  ^ {|
layout(location = 0) in vec2 cell;   // where it is, from the player
layout(location = 1) in vec2 slot;   // where it is painted in the sheet
layout(location = 2) in vec2 look;   // what it is, and how much of it shows
uniform vec2 camera;                 // in cells, what is in the middle of the screen
uniform vec2 screen;                 // in cells
uniform vec2 place;                  // of the cell of the player, in the sheet
uniform sampler2D lights;
uniform sampler2D sights;
out vec2 at;                         // in pixels of the sheet, from the corner of the picture
out vec2 from_corner;                // in cells
flat out vec2 origin;
flat out ivec2 texel;
flat out int height;
flat out int kind;
flat out float shown;
flat out float light;
flat out vec4 sight;
|}
  ^ light_at
  ^ {|
void main() {
  kind = int(look.x);
  shown = look.y;
  bool is_high = kind == 1 || kind == 2 || kind == 5;
  height = is_high ? THINGS_HEIGHT : GROUND_HEIGHT;
  texel = ivec2(int(slot.x) * int(CELL.x), int(slot.y) * SLOT_HEIGHT + (is_high ? GROUND_HEIGHT : 0));
  vec2 corner = vec2(gl_VertexID & 1, gl_VertexID >> 1);
  at = corner * vec2(CELL.x, height);
  from_corner = (at - vec2(0., is_high ? BEHIND : 0.)) / CELL;
  origin = cell;
  light = light_at(lights, cell + 0.5).r * BRIGHTEST;
  sight = textureLod(sights, (place + cell + 0.5) / SHEET, 0.);
  vec2 position = (cell + from_corner - camera) / screen * 2.;
  gl_Position = vec4(position.x, -position.y, 0., 1.);
}
|}
;;

let pixels =
  precision
  ^ sizes
  ^ {|
in vec2 at;
in vec2 from_corner;
flat in vec2 origin;
flat in ivec2 texel;
flat in int height;
flat in int kind;
flat in float shown;
flat in float light;
flat in vec4 sight;
uniform vec2 zoom;                   // pixels of the screen for one of the sheet
uniform vec2 place;
uniform sampler2D colors;
uniform sampler2D finishes;
uniform sampler2D lights;
uniform sampler2D sights;            // see Stage
out vec4 result;
|}
  ^ light_at
  ^ {|
vec4 color_at(ivec2 i) {
  i = clamp(i, ivec2(0), ivec2(int(CELL.x), height) - 1);
  vec4 color = texelFetch(colors, texel + i, 0);
  return vec4(color.rgb * color.a, color.a);
}

ivec2 nearest() {
  ivec2 i = ivec2(at);
  if (kind != 2 || color_at(i).a > 0.) return i;
  // Right between two walls, each could take it for a pixel of the other.
  ivec2 above = ivec2(at - vec2(0., 0.02)), below = ivec2(at + vec2(0., 0.02));
  return color_at(above).a > 0. ? above : below;
}

// Pixels of the sheet have sharp sides, but not sharper than the screen can show: this is
// what lets things move by less than a pixel.
vec4 sharp_color() {
  vec2 from_middle = at - 0.5;
  ivec2 i = ivec2(floor(from_middle));
  vec2 k = clamp((fract(from_middle) - 0.5) * zoom + 0.5, 0., 1.);
  vec4 a = color_at(i), b = color_at(i + ivec2(1, 0));
  vec4 c = color_at(i + ivec2(0, 1)), d = color_at(i + ivec2(1, 1));
  // Where a wall ends another may start, and nothing must show in between.
  if (kind == 2 && min(min(a.a, b.a), min(c.a, d.a)) == 0.) return color_at(nearest());
  return mix(mix(a, b, k.x), mix(c, d, k.x), k.y);
}

float rise(float k) { return smoothstep(0.3, 0.9, k); }

vec3 shine(vec3 color, vec2 where) {
  vec4 l = light_at(lights, where);
  float bright = l.r * BRIGHTEST;
  vec3 lit = color * vec3(bright * (0.95 + 0.5 * l.a), vec2(bright * (1. - l.a)));
  vec3 lamp = vec3(255., 214., 96.) / 255.;
  vec3 day = vec3(236., 248., 255.) / 255.;
  float dim = 0.3 + 0.7 * bright;
  return l.g > l.b ? mix(lit, lamp * dim, l.g) : mix(lit, day * dim, l.b);
}

vec3 remember(vec3 color) {
  float grey = dot(color, vec3(0.3, 0.5, 0.2));
  return mix(0.5 * mix(color, vec3(grey), 0.35), vec3(6., 16., 30.) / 255., 0.2);
}

// Whether what stands in the cell is that high, in pixels of the sheet, and shows through
// people. Some things only do when they are on them.
bool shows(ivec2 cell, float high) {
  ivec2 size = ivec2(SHEET);
  int thing = int(texelFetch(sights, ((cell % size) + size) % size, 0).a * 255. + 0.5);
  bool is_under = cell == ivec2(floor(place + origin + 0.5));
  return float(thing / 16) >= high && (is_under || thing % 16 == 0);
}

bool is_on_something(vec2 where) {
  vec2 cell = floor(where);
  float from_front = (cell.y + 1. - where.y) * CELL.y;
  ivec2 i = ivec2(cell);
  return shows(i, from_front) || shows(i + ivec2(0, 1), from_front + CELL.y);
}

float noise(vec2 p) { return fract(52.9829189 * fract(dot(p, vec2(0.06711056, 0.00583715)))); }

void main() {
  vec4 color = sharp_color();
  if (color.a < 0.004) discard;
  vec3 pure = color.rgb / color.a;
  vec2 where = origin + from_corner;
  ivec2 i = clamp(nearest(), ivec2(0), ivec2(int(CELL.x), height) - 1);
  vec2 finish = texelFetch(finishes, texel + i, 0).rg;
  float least = finish.x;
  float plan = floor(finish.y * 255. + 0.5);

  vec3 seen = least == 0. ? shine(pure, where) : pure * (least > 0.99 ? 1. : max(least, light));
  float seen_part, known_part;
  if (kind >= 3) {
    seen_part = shown;
    known_part = 0.;
    if (kind == 3) seen_part *= sight.r;
    if (kind == 5 && is_on_something(place + where)) seen_part *= SEE_THROUGH;
  } else if (plan == WHOLE) {
    seen_part = sight.r;
    known_part = sight.b;
  } else {
    float row = kind == 0 ? from_corner.y : (plan + 0.5) / CELL.y;
    vec4 around = textureLod(sights, (place + origin + vec2(from_corner.x, row)) / SHEET, 0.);
    seen_part = rise(kind == 2 ? around.r : around.g);
    known_part = rise(around.b);
  }
  vec3 known = least == 0. ? remember(pure) : 0.36 * pure;
  known_part *= 1. - seen_part;
  result = vec4(seen * seen_part + known * known_part, seen_part + known_part) * color.a;
  // So little that nobody sees it, but without it there are steps in the dark.
  result.rgb += (noise(gl_FragCoord.xy) - 0.5) / 255. * result.a;
}
|}
;;

let everywhere =
  precision
  ^ {|
out vec2 at;
void main() {
  vec2 corner = vec2(gl_VertexID & 1, gl_VertexID >> 1);
  at = corner * 2. - 1.;
  gl_Position = vec4(at.x, -at.y, 0., 1.);
}
|}
;;

(* The sign of a staircase on the screen, see {!Glow.stairs}. *)
let around_a_place =
  precision
  ^ {|
uniform vec2 middle;                 // both from -1 to 1 on the screen
uniform vec2 radius;
out vec2 at;
void main() {
  at = vec2(gl_VertexID & 1, gl_VertexID >> 1) * 2. - 1.;
  vec2 position = middle + at * radius;
  gl_Position = vec4(position.x, -position.y, 0., 1.);
}
|}
;;

let sign_of_stairs =
  precision
  ^ {|
in vec2 at;
uniform float strength;
uniform vec3 color;
out vec4 result;
void main() {
  float far = length(at), size = 0.33;
  float ring = (0.12 + 0.88 * smoothstep(0.5, 0.68, far)) * (1. - smoothstep(0.7, 1., far));
  float top = size - (floor(3. * (at.x + size) / (2. * size)) + 1.) * 2. * size / 3.;
  bool is_step = abs(at.x) < size && at.y < size && at.y > top;
  float k = strength * (is_step ? 1. : ring);
  result = vec4(color * k, k);
}
|}
;;

(* See {!Glow}, which does the same in a terminal. *)
let glow =
  precision
  ^ {|
in vec2 at;
uniform float time;
uniform float ratio;                 // of the width to the height
uniform vec2 heart;                  // how strong it beats, and how much it squeezes
uniform vec2 scent;                  // where it comes from, in degrees, and how strong it is
uniform vec2 scent_before;
out vec4 result;

uint mixed(uvec3 p) {
  uint h = p.x * 374761393u + p.y * 668265263u + p.z * 1440662683u;
  h = (h ^ (h >> 13)) * 1274126177u;
  return h ^ (h >> 16);
}
float chance(ivec3 p) { return float(mixed(uvec3(p)) & 0xffffu) / 65535.; }

float noise(vec3 p) {
  ivec3 i = ivec3(floor(p));
  vec3 k = smoothstep(0., 1., fract(p));
  vec2 o = vec2(0., 1.);
  #define C(x, y, z) chance(i + ivec3(x, y, z))
  return mix(
    mix(mix(C(0,0,0), C(1,0,0), k.x), mix(C(0,1,0), C(1,1,0), k.x), k.y),
    mix(mix(C(0,0,1), C(1,0,1), k.x), mix(C(0,1,1), C(1,1,1), k.x), k.y),
    k.z);
}
float cloud(vec3 p) { return 0.75 * noise(p) + 0.25 * noise(p * vec3(2.1, 2.1, 1.7)); }

float smoke(vec2 scent, float far) {
  if (scent.y <= 0. || far <= 0.6) return 0.;
  float turn = degrees(atan(at.y, at.x * ratio)) - scent.x;
  turn -= 360. * round(turn / 360.);
  if (abs(turn) >= 45.) return 0.;
  float along = turn / 20.;
  float inwards = far * 3.2 + 0.7 * time;
  float curl = cloud(vec3(along, inwards, 0.5 * time)) - 0.5;
  float thick = cloud(vec3(along + 0.9 * curl + 40., inwards + 0.6 * curl, 0.35 * time));
  float sideways = 1. - smoothstep(0., 40., abs(turn + 18. * curl));
  float near_edge = smoothstep(0.62, 1.15, far + 0.35 * (thick - 0.5));
  return min(0.95, scent.y * sideways * near_edge * (0.7 + 0.6 * thick));
}

float beat(float far) {
  if (heart.x <= 0. || far <= 0.5) return 0.;
  float thick = cloud(vec3(2.6 * at + 9., 0.6 * time));
  float near_edge = smoothstep(0.8, 1.4, far + heart.y + 0.3 * (thick - 0.5));
  return min(0.95, heart.x * near_edge * (0.75 + 0.5 * thick));
}

void main() {
  float far = length(at);
  float clear = (1. - beat(far)) * (1. - smoke(scent, far)) * (1. - smoke(scent_before, far));
  result = vec4(1. - clear);
}
|}
;;

(* It is computed for few pixels, as it is blurred. *)
let glow_on_screen =
  precision
  ^ {|
in vec2 at;
uniform sampler2D glow;
out vec4 result;
float noise(vec2 p) { return fract(52.9829189 * fract(dot(p, vec2(0.06711056, 0.00583715)))); }
void main() {
  float k = textureLod(glow, vec2(0.5 + 0.5 * at.x, 0.5 - 0.5 * at.y), 0.).r;
  k = clamp(k + (noise(gl_FragCoord.xy) - 0.5) / 128. * step(0.002, k), 0., 1.);
  result = vec4(vec3(200., 16., 24.) / 255. * k, k);
}
|}
;;
