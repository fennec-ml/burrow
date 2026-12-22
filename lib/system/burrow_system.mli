(** What the date expressions need of the machine: its clock, and time zones by name from its [zoneinfo] files. *)

val install : unit -> unit
(** [burrow] and [burrow.db] do this when they are linked. *)

val now : unit -> int64
(** Milliseconds since 1970. *)

val zone : string -> Burrow_core.Query.Calendar.zone option
(** [None] for a name the system does not know, and for every name where there are no such files: Alpine needs the package
    [tzdata]. *)
