(** [mapReduce], which is an aggregation whose stages call functions in JavaScript: see {!Query.Script}. *)

val fields : (string * Fields.kind) list

val databases : Ask.t -> string list
(** its own, and the one that it writes into *)

val writes : Ask.t -> bool
(** Whether what comes of it is kept in a collection. *)

val as_aggregate : Ask.t -> Ask.t
(** The [aggregate] that does the same, for whoever only wants to know what is done.
    @raise Query.Refused.Refused if it cannot be understood *)

val run : Ask.t -> Answer.t
