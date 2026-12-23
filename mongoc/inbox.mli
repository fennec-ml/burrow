(** Where the fibers of a domain wait for what the threads of connections do for them. *)

val ask : (Raw.inbox -> int -> Raw.job) -> Raw.outcome
(** Sends a job that says in this inbox, under this ticket, that it is done. Only this fiber waits, and when it is cancelled the
    job is dropped. *)

val block : (Raw.inbox -> int -> Raw.job) -> Raw.outcome
(** The same without a scheduler: nothing else runs in this thread meanwhile. *)
