(*
 * Copyright (C) 2021 Thomas Leonard
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *)

(* Vendored from gemini-eio (https://gitlab.com/talex5/gemini-eio),
   src/notty_eio.ml — an Eio driver for Notty terminals.

   Adapted to OxCaml's notty-community, whose SIGWINCH hook takes a [portable]
   callback: OCaml may run a signal handler on any domain, so the handler must
   not touch the terminal's plain mutable state. *)

open Eio.Std
open Notty

module Term = struct
  type t =
    { trm : Tmachine.t;
      input : Eio_unix.source_ty r;
      ibuf : Cstruct.t; (* Scratch buffer for [event] *)
      iparse : Unescape.t; (* Input parser *)
      output : Eio_unix.sink_ty r;
      obuf : Buffer.t; (* Pending output *)
      shown : Display.Writer.t; (* What was already sent *)
      cleanup : (unit -> unit) Queue.t; (* Actions to perform on release *)
      need_resize : bool Atomic.t; (* Set by the SIGWINCH handler, from any domain *)
      mutable hook : Eio.Switch.hook
    }

  let write t =
    Tmachine.output t.trm t.obuf;
    let out = Buffer.contents t.obuf in
    Buffer.clear t.obuf;
    Eio.Flow.copy_string out t.output
  ;;

  let release t =
    Eio.Switch.remove_hook t.hook;
    Queue.iter (fun f -> f ()) t.cleanup;
    if Tmachine.release t.trm then write t
  ;;

  let cap_for_fd x =
    Eio_unix.Fd.use_exn "cap_for_fd" (Eio_unix.Resource.fd x)
    @@ fun fd -> Notty_unix.Private.cap_for_fd fd
  ;;

  (* Straight to the terminal: Notty would build an image, and send whole lines again as
     soon as something in them changed. *)
  let show t display =
    Display.Writer.update t.shown display ~send:(fun changes ->
      Eio.Flow.write t.output [ changes ])
  ;;

  let set_size t dim = Tmachine.set_size t.trm dim
  let size t = Tmachine.size t.trm
  let with_cleanup t (`Revert fn) = Queue.add fn t.cleanup

  let rec input_events ~on_event t =
    (match Unescape.next t.iparse with
     | #Unescape.event as r -> on_event r
     | `End -> raise End_of_file
     | `Await ->
       let len = read_whole_keys t (Eio.Flow.single_read t.input t.ibuf) in
       let ibuf = Cstruct.to_bytes t.ibuf ~len in
       Unescape.input t.iparse ibuf 0 len);
    input_events ~on_event t

  (* An escape at the end is either the key, or the start of a longer sequence whose
     rest is about to arrive. *)
  and read_whole_keys t len =
    if len < Cstruct.length t.ibuf && Cstruct.get_char t.ibuf (len - 1) = '\027'
    then (
      let more =
        Fiber.first
          ~combine:Int.max
          (fun () -> Eio.Flow.single_read t.input (Cstruct.shift t.ibuf len))
          (fun () ->
            Eio_unix.sleep 0.05;
            0)
      in
      if more = 0 then len else read_whole_keys t (len + more))
    else len

  (* The handler can run at any point; the size is only changed from a fiber. *)
  let watch_size ~on_event t =
    let resized = Eio.Condition.create () in
    let previous = Sys.Safe.signal Sys.sigwinch Signal_default in
    Eio_unix.set_signal
      Sys.sigwinch
      (Signal_handle
         (fun _ ->
           Atomic.set t.need_resize true;
           Eio.Condition.broadcast resized));
    with_cleanup t (`Revert (fun () -> Sys.Safe.set_signal Sys.sigwinch previous));
    fun () ->
      Eio.Condition.loop_no_mutex resized (fun () ->
        if Atomic.exchange t.need_resize false
        then (
          Eio_unix.Fd.use_exn "winsize" (Eio_unix.Resource.fd t.output) (fun output ->
            Notty_unix.winsize output |> Option.iter (set_size t));
          Display.Writer.forget t.shown;
          on_event `Resize);
        None)
  ;;

  let run ?(nosig = true) ?(mouse = true) ?(bpaste = true) ~input ~output ~on_event fn =
    (* Note: Notty uses [input_fd] during shutdown, so must hold it open until release: *)
    Eio_unix.Fd.use_exn "notty" (Eio_unix.Resource.fd input)
    @@ fun input_fd ->
    Switch.run
    @@ fun sw ->
    let input = (input :> Eio_unix.source_ty r) in
    let output = (output :> Eio_unix.sink_ty r) in
    let need_resize = Atomic.make false in
    let t =
      { trm = Tmachine.create ~mouse ~hover:false ~bpaste (cap_for_fd output);
        input;
        ibuf = Cstruct.create 1024;
        iparse = Unescape.create ();
        output;
        obuf = Buffer.create 256;
        shown = Display.Writer.create ();
        hook = Eio.Switch.null_hook;
        cleanup = Queue.create ();
        need_resize
      }
    in
    t.hook <- Switch.on_release_cancellable sw (fun () -> release t);
    with_cleanup t @@ Notty_unix.Private.setup_tcattr ~nosig input_fd;
    let watch = watch_size ~on_event t in
    (* Being killed must not leave the terminal unusable. *)
    let killed, kill = Promise.create () in
    let on_kill signal =
      let previous = Sys.Safe.signal signal Signal_default in
      Eio_unix.set_signal
        signal
        (Signal_handle (fun _ -> ignore (Promise.try_resolve kill () : bool)));
      with_cleanup t (`Revert (fun () -> Sys.Safe.set_signal signal previous))
    in
    List.iter on_kill [ Sys.sigterm; Sys.sighup; Sys.sigint ];
    Eio_unix.Fd.use_exn "winsize" (Eio_unix.Resource.fd output) (fun output_fd ->
      Notty_unix.winsize output_fd |> Option.iter (set_size t));
    write t;
    Fiber.fork_daemon ~sw watch;
    Fiber.fork_daemon ~sw (fun () -> input_events ~on_event t);
    Fiber.first
      (fun () -> fn t)
      (fun () ->
        Promise.await killed;
        failwith "terminated")
  ;;
end
