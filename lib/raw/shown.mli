(** What a query shows of a document, if that is nothing but some of what is in it: C copies it from where the document lies, however large the rest is.

    What it does is what {!Burrow_core.Query.Projection.apply} says, and the documents that C does not know everything about are left to that. *)

type t

val of_query : Observer.query -> t option
(** [None] if something has to be computed, or if how well a document answers a [$text] is asked for. *)

val encode : t -> Raw.t -> string
val decode : t -> Raw.t -> Bson.t
