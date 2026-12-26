(** A connection on its way from one domain to another, belonging to nobody but the holder
    of this value. It is [unique], so the compiler checks that it is used only once: a
    connection can't be served by two domains, nor closed by one while the other is
    using it. *)

include (struct
  type t = Unix.file_descr

  let detach socket =
    match Eio_unix.Fd.remove (Eio_unix.Net.fd socket) with
    | Some fd -> fd
    | None -> invalid_arg "Socket.detach: already closed"
  ;;

  let attach ~sw fd = Eio_unix.Net.import_socket_stream ~sw ~close_unix:true fd
  let close fd = Unix.close fd
end :
sig
  type t : value mod contended portable

  (** Takes the connection from the switch and the domain it belongs to. *)
  val detach : _ Eio_unix.Net.stream_socket -> t @ unique

  (** Gives it to the current domain, and to a switch that will close it. *)
  val attach
    :  sw:Eio.Switch.t
    -> t @ unique
    -> [ `Unix_fd | Eio_unix.Net.stream_socket_ty ] Eio.Std.r

  val close : t @ unique -> unit
end)
