(** Calculating where the documents lie, many of them at once. What only OCaml knows of a value it is asked for, and then all goes on with that: what a
    DBPointer on the way to a field has there, or what a letter is to a collation that has not been met before. *)

type t

val begin_ : ?collation:Query.Collation.t -> ?pace:(unit -> unit) -> matches:(Raw.t -> bool) -> Query.Calculation.t -> t
(** @param collation the one by which texts are the same, and with which the test was compiled
    @param pace lets others go on, before each call that takes a while, and is {!Burrow_core.Query.Pace.now}
    @param matches says whether a document counts if the test does not know *)

val close : t -> unit

(** {2 What comes to it}

    Each of these can come after the other, unless it {!was_shared}. *)

val follow : ?helpers:int -> t -> Scan.t -> unit
(** All documents that this scan leads to, and that pass the test if there is one. If they are many, {!Helpers.most} threads help, unless most of the work
    is what only OCaml can do.
    @param helpers so many of them, whatever the work is *)

val was_shared : t -> bool
(** Whether they did. Then nothing else can come. *)

val read : t -> Source.t -> unit
(** The same with all of a source, which has the fields of {!Burrow_core.Query.Calculation.t} in the same order. *)

val give : ?times:int -> ?passing:bool -> t -> Raw.t list -> unit
(** The same with these, but nobody asks about those that are [sure] already.
    @param times for how many documents each of them stands, whose number is all that an output wants of them
    @param passing they are gone when the next ones come, as {!Columns.documents} are *)

val arrived : t -> int
(** How many documents have counted. *)

val odd : t -> int
(** How many values C has asked OCaml for. *)

(** {2 What comes of it}

    In the order in which the groups were found. Once, and before the transaction is over. *)

val groups : t -> Query.Grouping.t -> Query.Calculation.output list -> Bson.t Seq.t
val values : t -> Bson.t Seq.t
