(** What a program with nothing but [burrow.core] does not have: a clock for [$$NOW] and [$currentDate], time zones by name, which come from the
    [zoneinfo] files of the machine, the properties of Unicode for [\p{L}] in a regular expression, and the orders of the languages, see [Burrow_collation].

    {[
      let () = Burrow_system.install ()

      let overdue orders =
        Minimongo.fetch (Minimongo.find orders ~selector:(Ejson.of_string {|{"$expr": {"$lt": ["$due", "$$NOW"] }}|}) ())
    ]}

    This does not work in JavaScript. A page sets {!Burrow_core.Query.Calendar.now} instead. *)

val install : unit -> unit
(** To be called when the program starts. One with [burrow] or [burrow.db] need not: they do it when they are linked. *)

val look_in : string -> unit
(** A folder with time zones that is asked before those where a system usually has them. To be named before the first query. *)

val now : unit -> int64
(** Milliseconds since 1970. *)

val zone : string -> Burrow_core.Query.Calendar.zone option
(** [None] for a name the system does not know, and for every name where there are no such files: Alpine needs the package
    [tzdata]. *)

(** {1 What this process may use}

    In a container it can be less than the machine has. *)

val processors : unit -> int

val memory_limit : unit -> int option
(** Bytes, if there is a limit. *)
