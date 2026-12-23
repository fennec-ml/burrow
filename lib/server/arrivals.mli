(** Waiting for what arrives at the sockets of thousands of clients.

    Where there is no io_uring, as on a Mac and in most containers, Eio asks the system about every descriptor that a fiber waits for
    whenever it looks what there is to do, which is several times for each command. Beside a thousand clients who say nothing, as those
    do who wait for a change stream, a small write was twenty times the work. So they wait in a queue of the system's own, and Eio only
    for that queue.

    {[
      let arrivals = Arrivals.make ~sw ~alone:false in
      Arrivals.await arrivals fd;
      Unix.read fd bytes 0 1000
    ]} *)

type t

val make : sw:Eio.Switch.t -> alone:bool -> t
(** @param alone nothing else is done in this domain than to serve these clients. Then others can wait for a fifth of a millisecond while it is
    looked whether the one that was served last says something again at once, which is most of what a small command takes on a Mac. *)

val await : t -> Unix.file_descr -> unit
(** Until there is something to read, or it is known that there will be nothing any more. *)
