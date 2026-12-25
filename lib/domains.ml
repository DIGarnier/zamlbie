(** The domains that run the matches, as few of them as the load needs.

    A match and the connections of its players all live on one domain, its home. They
    then talk to each other without waking another domain up, which costs more than all
    the rest. Every domain also has to stop for each minor collection of any other, so
    one with little to do is a burden rather than a help: a domain is only started once
    those before it have enough to do, and stops when it runs out of work. *)

open Eio.Std

(** The number of a domain. The first, 0, is the one that called {!create}. *)
type home = int

include (struct
  type domain =
    { jobs : (unit -> unit) Eio.Stream.t;
      (* The sum of what was reserved by {!choose_home}. *)
      load : int Atomic.t
    }

  type t =
    { domains : domain array;
      enough : int
    }

  let run t home job = Eio.Stream.add t.domains.(home).jobs job

  let run_safely ~on_crash job =
    try job () with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> on_crash exn
  ;;

  (* Runs [first] and all the jobs that come after, until there was nothing to do for a
     while. *)
  let work ~clock ~linger ~on_crash jobs first =
    Switch.run (fun sw ->
      let running = ref 0 in
      let start job =
        incr running;
        Fiber.fork ~sw (fun () ->
          Fun.protect ~finally:(fun () -> decr running) (fun () -> run_safely ~on_crash job))
      in
      let rec loop () =
        let next =
          Fiber.first
            (* Both may succeed at once, and a job must not be lost. *)
            ~combine:(fun a b -> if Option.is_some a then a else b)
            (fun () -> Some (Eio.Stream.take jobs))
            (fun () ->
              Eio.Time.Mono.sleep clock linger;
              None)
        in
        match next with
        | Some job ->
          start job;
          loop ()
        | None -> if !running > 0 then loop ()
      in
      start first;
      loop ())
  ;;

  let create ?(linger = 10.) ~sw ~domain_mgr ~clock ~count ~enough ~on_crash () =
    let new_domain home =
      let jobs = Eio.Stream.create 32 in
      Fiber.fork_daemon ~sw (fun () ->
        let rec serve () =
          (if home = 0
           then (
             let job = Eio.Stream.take jobs in
             Fiber.fork ~sw (fun () -> run_safely ~on_crash job))
           else (
             let first = Eio.Stream.take jobs in
             Eio.Domain_manager.run domain_mgr (fun () ->
               work ~clock ~linger ~on_crash jobs first)));
          serve ()
        in
        serve ());
      { jobs; load = Atomic.make 0 }
    in
    { domains = Array.init count new_domain; enough }
  ;;

  let choose_home t ~load =
    let current home = Atomic.get t.domains.(home).load in
    let rec choose home least_loaded =
      if home >= Array.length t.domains
      then least_loaded
      else if current home + load <= t.enough
      then home
      else
        choose
          (home + 1)
          (if current home < current least_loaded then home else least_loaded)
    in
    let home = choose 0 0 in
    ignore (Atomic.fetch_and_add t.domains.(home).load load : int);
    home
  ;;

  let release t home ~load =
    ignore (Atomic.fetch_and_add t.domains.(home).load (-load) : int)
  ;;
end :
sig
  type t

  (** At most [count] domains, the calling one included. Another one is started when
      the load of those before it would exceed [enough], and stops after [linger] seconds
      without anything to do. *)
  val create
    :  ?linger:float
    -> sw:Switch.t
    -> domain_mgr:_ Eio.Domain_manager.t
    -> clock:_ Eio.Time.Mono.t
    -> count:int
    -> enough:int
    -> on_crash:(exn -> unit)
    -> unit
    -> t

  (** Picks a domain for something that will add [load] to it, until {!release}. *)
  val choose_home : t -> load:int -> home

  val release : t -> home -> load:int -> unit

  (** Runs a job in a new fiber of that domain. Can be called from any domain. *)
  val run : t -> home -> (unit -> unit) -> unit
end)
