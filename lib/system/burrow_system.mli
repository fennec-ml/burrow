(** What a browser has of its own, and a program does not: the clock, time zones by name, which come from the [zoneinfo] files of the
    machine, the properties of Unicode for [\p{L}] in a regular expression, the orders of the languages for collations, and other processes that were
    forked from it. *)

val install : unit -> unit
(** [burrow] and [burrow.db] do this when they are linked. *)

val look_in : string -> unit
(** A folder with time zones that is asked before those where a system usually has them. To be named before the first query. *)

val now : unit -> int64
(** Milliseconds since 1970. *)

val zone : string -> Burrow_core.Query.Calendar.zone option
(** [None] for a name the system does not know, and for every name where there are no such files: Alpine needs the package
    [tzdata]. *)
