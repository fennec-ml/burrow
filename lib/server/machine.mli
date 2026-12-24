(** The machine this runs on, and what this process takes of it.

    {[
      Printf.printf "%s, %d bytes" Machine.system.name (Machine.usage ()).resident (* Linux, 73400320 bytes *)
    ]} *)

type system = { name : string; release : string; version : string; architecture : string }

val system : system

val memory : int
(** Bytes, all there are. *)

val limit : int
(** And those that this process may have, which can be fewer in a container. *)

val limit_by : (string -> string option) -> int
(** By what is in these files, of which some may not be there. {!limit} is by those of the machine. *)

val cores : int
(** Those that this process may use. *)

val open_files : unit -> int
(** How many this process may have at a time. A connection is one, too. *)

type usage = {
  resident : int;  (** bytes of memory, and what of the databases is mapped into it *)
  addresses : int;  (** bytes that have an address *)
  faults : int;  (** pages that had to come from the disk *)
}

val usage : unit -> usage

(** {1 Commands} *)

val host_info : Ask.t -> Answer.t
