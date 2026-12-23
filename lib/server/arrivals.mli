(** Waiting for what arrives at the sockets of thousands of clients.

    Where there is no io_uring, as on a Mac and in most containers, Eio asks the system about every descriptor that a fiber waits for
    whenever it looks what there is to do, which is several times for each command. Beside a thousand clients who say nothing, as those
    do who wait for a change stream, a small write was twenty times the work. So they wait in a queue of the system's own, and Eio only
    for that queue.

    {[
      let arrivals = Arrivals.make ~sw in
      Arrivals.await arrivals fd;
      Unix.read fd bytes 0 1000
    ]} *)

type t

val make : sw:Eio.Switch.t -> t

val await : t -> Unix.file_descr -> unit
(** Until there is something to read, or it is known that there will be nothing any more. *)
