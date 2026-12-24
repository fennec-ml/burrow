(** A document that the validator of a collection does not take.

    {[
      if not (Query.Matcher.matches (Query.Matcher.compile rule) doc) then Query.Invalid.refuse ~rule doc
    ]} *)

val refuse : ?collation:Collation.t -> rule:Bson.t -> Bson.t -> 'a
(** 121, with the [_id] of the document and {!why}. The collation is that of the collection. *)

val why : (?collation:Collation.t -> rule:Bson.t -> Bson.t -> string) ref
(** What of the rule the document does not meet. That takes many words, so nothing is said of it until somebody sets this, as [burrow.db] does. *)
