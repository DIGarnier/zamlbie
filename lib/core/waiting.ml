(** What players are told until the next game starts. *)

type t =
  { here : int;  (** How many players are there. Practice has none: nobody is waited for. *)
    seats : int;  (** The game starts at once when they are all taken. *)
    ready : int;  (** How many asked for it to start. *)
    is_ready : bool;  (** Whether this one did. *)
    starts_in : int option  (** Seconds until it starts, even if the others didn't ask. *)
  }

(** Nobody plays against no one. *)
let can_ask { here; is_ready; _ } = here > 1 && not is_ready

(** [waited] is for how many seconds the player has seen this. *)
let seconds_left t ~waited =
  Option.map (fun seconds -> Int.max 0 (seconds - waited)) t.starts_in
;;

(** Before the first game of this player: the others may have played some already, and
    whoever joins them is ready. *)
let first_game ({ here; seats; ready; is_ready; _ } as t) ~waited =
  match seconds_left t ~waited with
  | Some seconds -> Printf.sprintf "Starts in %d s" seconds
  | None when here > 1 && is_ready -> Printf.sprintf "%d of %d ready" ready here
  | None when here > 1 -> Printf.sprintf "%d of %d are here" here seats
  | None -> "Waiting for others"
;;

(** Before those that follow. *)
let next_game ({ here; ready; _ } as t) ~waited =
  match (here, seconds_left t ~waited) with
  | 0, _ -> "This was only practice"
  | 1, _ -> "You're alone. More can join"
  | _, None -> Printf.sprintf "%d of %d ready" ready here
  | _, Some seconds -> Printf.sprintf "%d of %d ready, %d s left" ready here seconds
;;
