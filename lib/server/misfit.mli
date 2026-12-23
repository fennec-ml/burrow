(** Why the validation of a collection has not taken a document, as MongoDB tells it to who wanted to write it. *)

val info : ?collation:Query.Collation.t -> rule:Bson.t -> Bson.t -> Bson.t
(** What an error 121 has as its [errInfo]. The collation is that of the collection. *)
