(** Calculating where the documents lie, many of them at once. *)

type t

val begin_ : ?collation:Query.Collation.t -> ?pace:(unit -> unit) -> matches:(Raw.t -> bool) -> Query.Calculation.t -> t
(** @param collation the one by which texts are the same, and with which the test was compiled
    @param pace lets others go on, before each call that takes a while, and is {!Burrow_core.Query.Pace.now}
    @param matches says whether a document counts if the test does not know *)

val close : t -> unit

(** {2 What comes to it}

    Each of these can come after the other. They are [false] if there is something that only OCaml knows, like the values of an array on the way to a field
    that is grouped by, or with a collation a letter that is not an English one: then all has to begin again there. *)

val follow : t -> Scan.t -> bool
(** All documents that this scan leads to, and that pass the test if there is one. *)

val read : t -> Source.t -> bool
(** The same with all of a source, which has the fields of {!Burrow_core.Query.Calculation.t} in the same order. *)

val give : ?times:int -> ?passing:bool -> t -> Raw.t list -> bool
(** The same with these, but nobody asks about those that are [sure] already.
    @param times for how many documents each of them stands, whose number is all that an output wants of them
    @param passing they are gone when the next ones come, as {!Columns.documents} are *)

val arrived : t -> int
(** How many documents have counted. *)

(** {2 What comes of it}

    In the order in which the groups were found. Once, and before the transaction is over. *)

val groups : t -> Query.Grouping.t -> Query.Calculation.output list -> Bson.t Seq.t
val values : t -> Bson.t Seq.t
