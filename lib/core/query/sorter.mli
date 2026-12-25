(** The order a sort specification asks for: [{age: -1, name: 1}].

    A document with an array sorts by the element that puts it furthest to the front, as in MongoDB: the smallest going up, the
    largest going down. All the fields inside of the array are those of one element. An array that a stage made the [_id] is
    taken as a whole, if there is no other field.

    {[
      let oldest_first = Query.Sorter.compile (Bson.doc [ ("age", Bson.int (-1)) ]) in
      Query.Sorter.sort ~limit:10 oldest_first people
    ]} *)

type t
(** @canonical Burrow_core.Query.Sorter.t *)

val compile : ?alone:bool -> ?vars:Vars.t -> Bson.t -> t
(** [alone] is false for an order that comes behind another one, as inside of the partitions of a window.
    @param vars for the collation, and whether [{$meta: "textScore"}] can be sorted by
    @raise Refused.Refused for a direction other than 1 and -1, and for a name that is none *)

val of_find : ?vars:Vars.t -> Bson.t -> t
(** The [sort] of a query, which may also be [{$natural: 1}], as the documents lie in the collection, or [{$natural: -1}]. *)

val none : t
(** No order: everything stays as it comes. *)

val of_top : ?vars:Vars.t -> Bson.t -> t
(** The order of [$topN] and the like, where the [_id] is no exception and a number in a path nothing but the name of a field. *)

val fields : t -> (string * int) list
(** Each field with 1 or -1. *)

val before : string -> t -> (t * int) option
(** If this is the last field, the order by those in front of it, and its direction. Where no two documents have the same there, one behind it would say
    nothing about the order, but one with an array can still be refused. *)

val paths : t -> Path.t list
(** Those of the fields. *)

val takes_all : t -> bool
(** Whether there is no document that it refuses. One with two arrays can only be refused by two fields, and an ambiguous one by a
    number in a path. *)

val parts : t -> (Expr.t * int) list option
(** Of an order {!of_top}, what a document goes by at each field, and 1 or -1. It is the value that is there, before the collation, or {!Path.empty} for an empty
    array. [None] if one of them is no field. *)

val natural : t -> bool
(** For [{$natural: 1}] and [{$natural: -1}]. There are no fields then, and the functions below leave everything as it comes. *)

val backwards : t -> bool
(** For [{$natural: -1}]. *)

val collation : t -> Collation.t option

val compare : t -> Bson.t -> Bson.t -> int
(** @raise Refused.Refused for a document that has two arrays among the fields, as {!Path.tuples} *)

val sort : ?limit:int -> t -> Bson.t list -> Bson.t list
(** Stable. With [limit], only the first so many, and at the price of only so many. *)

val keys : t -> Bson.t -> (Bson.t * bool) list
(** The value that a document goes by for each field, as the collation has it, and whether that one goes down. *)

val sort_by : ?limit:int -> t -> ('a -> Bson.t) -> 'a Seq.t -> 'a list
(** The same for anything that has a document to sort by. With [limit] it keeps no more than twice as many at a time. *)

(** {2 The key of a document}

    What {!compare} goes by, to be taken out once for many comparisons. *)

val key : t -> Bson.t -> Bson.t list
val compare_keys : t -> Bson.t list -> Bson.t list -> int

val prefix : t -> Bson.t list -> int
(** For {!Best.sort}: what comes first by {!compare_keys} has none that is larger. *)
