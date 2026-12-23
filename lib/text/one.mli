(** A search in one document, without an index. *)

val score : Fields.t -> Search.t -> Bson.t -> float option
(** How well the document answers it, if it does. *)

val holds : Fields.t -> Search.t -> Bson.t -> bool
(** All but the terms: whether it has the phrases and nothing that is excluded and, where case or diacritics count, a term just like that. *)

val contains : string -> string -> bool
(** Whether the second is somewhere in the first. *)
