(** [--fork]: the server goes on in a process that belongs to no terminal, and who has started it goes on once it can be
    reached. *)

val run : (ready:(unit -> unit) -> int) -> int
(** The exit code of this process: 0 once the other one has said that it is ready, or the code that it ended with before. It has
    to be called before there is another domain or thread. *)
