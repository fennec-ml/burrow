(** What a find with [returnKey] gives: not the documents, but what the index that led to them has of each. *)

val of_plan : by_id:bool -> ?collation:Query.Collation.t -> Query.Plan.about Query.Plan.t -> Bson.t -> Bson.t
(** The values of the first entry by which this plan comes upon the document. There is nothing in it if no index is read, or one of texts.
    If the document has several, for it has an array there, a mongod with another plan can come upon another one first.
    @param by_id if all documents are read a mongod does it through the index of the [_id], for that is the order, or the hint
    @param collation that of the collection
    @raise Query.Refused.Refused (72) for an index that has something else than the values: hashes, places, or sort keys *)
