(** A search in one document, without an index. *)

val terms : Fields.t -> ?only:(string -> bool) -> Bson.t -> (string * float) list
(** Each term in it, or some by their {!Term.key}, and what it adds to the score of a search for it, in their order. *)

val score : Fields.t -> Search.t -> Bson.t -> float option
(** How well the document answers it, if it does. *)

val holds : Fields.t -> Search.t -> Bson.t -> bool
(** All but the terms: whether it has the phrases and nothing that is excluded and, where case or diacritics count, a term just like that. *)

val contains : string -> string -> bool
(** Whether the second is somewhere in the first. *)
