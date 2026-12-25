(** Calculating where the documents lie, many of them at once. What only OCaml knows of a value it is asked for, and then all goes on with that: what a
    DBPointer on the way to a field has there, or what a letter is to a collation that has not been met before. *)

type t

val begin_ : ?collation:Query.Collation.t -> ?series:Buckets.t -> ?pace:(unit -> unit) -> matches:(Raw.t -> bool) -> Query.Calculation.t -> t
(** @param collation the one by which texts are the same, and with which the test was compiled
    @param series the documents that come to it are the buckets of this time series, and it is about the measurements in them. Not for one that is about [Rows].
    @param pace lets others go on, before each call that takes a while, and is {!Burrow_core.Query.Pace.now}
    @param matches says whether a document counts if the test does not know *)

val close : t -> unit

(** {2 What comes to it}

    Each of these can come after the other, but nothing after a {!follow} with helpers. If several documents have what a condition or an expression refuses, or
    cannot be read, they raise what is wrong with the first one, however many are looked at together. Only what groups begin with is asked for at the end, if
    nobody but OCaml knows it. *)

val follow : ?helpers:int -> ?begun:bool -> t -> Scan.t -> unit
(** All documents that this scan leads to, and that pass the test if there is one. If they are many, {!Helpers.most} threads help, unless most of the work
    is what only OCaml can do.
    @param helpers so many of them, whatever the work is
    @param begun what {!Scan.fill} has found last comes first, and there was nothing before that *)

val was_shared : t -> bool
(** Whether they were called. *)

val read : t -> Source.t -> unit
(** The same with all of a source, which has the fields of {!Burrow_core.Query.Calculation.t} in the same order. *)

val columns : t -> Burrow_lmdb.txn -> index:Burrow_lmdb.dbi -> documents:Burrow_lmdb.dbi -> int array -> int
(** The same with all documents of a collection that has an index of columns: with its {!Blocks.numbers} of the fields of the calculation. What it does not
    have is read out of the documents, and it says how many have been looked up. If [Rows] are asked for, they are these documents. *)

val give : ?times:int -> ?passing:bool -> t -> Raw.t list -> unit
(** The same with these, but nobody asks about those that are [sure] already.
    @param times for how many documents each of them stands, whose number is all that an output wants of them
    @param passing they are gone when the next ones come, as {!Columns.documents} are *)

val take : t -> t -> unit
(** [take t before] is the same with the documents that the groups of [before] become, without making more of them than somebody asks for. If [t] makes
    groups these have all that is theirs then, and [before] can be closed; but [Rows] are where [before] has them. They can come from nowhere else, but
    for {!columns}. *)

val sift : t -> Raw.t list -> Raw.t list
(** Those of these documents that count: the ones that are [sure], and whichever a {!Burrow_core.Query.Calculation.of_test} lets through. It can be asked
    again and again. *)

val arrived : ?level:int -> ?through:int -> t -> int
(** How many documents have counted, or got through so many of the [$match] stages in front of a group.
    @param level how many [$unwind] are before these: then it is about the documents that the last of them has made *)

val opened : t -> int
(** How many buckets of a time series have been opened. *)

val odd : t -> int
(** How many values C has asked OCaml for. *)

(** {2 What comes of it}

    Once, whether it is {!take} or {!documents}, and before the transaction is over. *)

val count : t -> int
(** How many they are. *)

val are_few : t -> int -> bool
(** Whether they are so many at most, and have gathered no more than ten times as many values in arrays. *)

val documents : ?only_keys:bool ref -> ?at_once:int -> t -> Raw.t list Seq.t
(** Those that the groups become, in the order in which these were found, or that of the [Rows]: so many of them as can be read at once, which are gone when the
    next ones come. But [Rows] out of {!columns} are documents of the collection, and stay.
    @param only_keys of these nobody needs more than the {!Raw.val-key} from when on this is true, so they are not looked up. They are there until {!close}.
    @param at_once so many of these come first, and then twice as many each time, as far as that goes *)
