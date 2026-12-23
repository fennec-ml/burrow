(** Why the validation of a collection has not taken a document, as MongoDB tells it to who wanted to write it. *)

val info : rule:Bson.t -> Bson.t -> Bson.t
(** What an error 121 has as its [errInfo]. *)
