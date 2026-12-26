type t = Game_t.config

(* For when servers.json can't be read. See {!Discovery}. *)
let default_server_url = "https://zamlbie.onrender.com"
let local_server_url = "http://127.0.0.1:7777"
let default_server_port = 7777
let default_server_interface = "0.0.0.0"

(* The server the player asks for, if any: [given] on the command line, or else in the
   environment. *)
let given_server_url given =
  let without_trailing_slashes url =
    let rec trim n = if n > 0 && url.[n - 1] = '/' then trim (n - 1) else n in
    String.sub url 0 (trim (String.length url))
  in
  let with_scheme url =
    match Uri.scheme (Uri.of_string url) with
    | Some ("http" | "https" | "ws" | "wss") -> url
    | _ when Base.String.is_substring url ~substring:"://" -> url
    | _ -> "http://" ^ url
  in
  let url = if Option.is_some given then given else Sys.getenv_opt "ZAMLBIE_SERVER_URL" in
  Option.map (fun url -> with_scheme (without_trailing_slashes url)) url
;;

(* Get server port from environment variable or default *)
let get_server_port () : int =
  (* Check PORT first (used by Render.com and other platforms), then ZAMLBIE_SERVER_PORT *)
  try Sys.getenv "PORT" |> int_of_string
  with Not_found ->
    (try Sys.getenv "ZAMLBIE_SERVER_PORT" |> int_of_string
     with Not_found -> default_server_port)
;;

(* Get server interface from environment variable or default *)
let get_server_interface () : string =
  try Sys.getenv "ZAMLBIE_SERVER_INTERFACE"
  with Not_found -> default_server_interface
;;

(* How many of the [cores] a container may keep busy, rounded up. Hosts seldom hide the
   cores of the machine: they limit the time spent on them, and Linux says so in files
   that [read] gives the content of. *)
let usable_cores ~read ~cores =
  let limit =
    let words file =
      Option.map (fun text -> String.split_on_char ' ' (String.trim text)) (read file)
    in
    let v1 = "/sys/fs/cgroup/cpu/cpu.cfs_" in
    match words "/sys/fs/cgroup/cpu.max" with
    | Some [ quota; period ] -> Some (quota, period)
    | Some _ | None ->
      (match (words (v1 ^ "quota_us"), words (v1 ^ "period_us")) with
       | Some [ quota ], Some [ period ] -> Some (quota, period)
       | _ -> None)
  in
  match limit with
  | None -> cores
  | Some (quota, period) ->
    (match (int_of_string_opt quota, int_of_string_opt period) with
     | Some quota, Some period when quota > 0 && period > 0 ->
       Int.min cores (((quota - 1) / period) + 1)
     (* No limit is "max", or -1. *)
     | _ -> cores)
;;

(* The most domains to run games on. The one that takes connections comes on top: it has so
   little to do that giving it a core of its own would waste most of it. *)
let get_worker_count () : int =
  let read file =
    match In_channel.(with_open_bin file input_all) with
    | text -> Some text
    | exception Sys_error _ -> None
  in
  let cores = Domain.recommended_domain_count () in
  match Option.bind (Sys.getenv_opt "ZAMLBIE_DOMAINS") int_of_string_opt with
  | Some count when count >= 1 -> Int.min count cores
  | Some _ | None -> usable_cores ~read ~cores
;;

let default_game_config : Game_t.config =
  { human_view_radius = 10;
    zombie_view_radius = 8;
    width = 20;
    height = 20;
    max_player_count = 2;
    time_limit = 120;
    tick_delta = 0.5;
    theme_name = `Default;
    walls_per_floor = 10;
    staircases_per_floor = 2;
    number_of_floor = 3;
    window_probability = 0.3
  }
;;
