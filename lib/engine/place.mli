(** Under which key a document lies in the table of its collection, whose order is the natural one: its [_id], or in a capped
    collection a number that counts up.

    {[
      Place.find w c (Bson.int 7) (* where {_id: 7} is, or would be *)
    ]} *)

val has_ids : Catalog.collection -> bool
(** All but {!Kind.profile} have. *)

val by_id : _ Catalog.work -> Catalog.collection -> bool
val ids : _ Catalog.work -> Catalog.collection -> Beside.ids

val of_entry : string * string -> string
(** Where the document of an entry of an index lies.
    @raise Store.Damaged if the entry does not say it *)

val shown : string -> Bson.t
(** As [{$meta: "recordId"}] shows it: a number, or bytes that say nothing but whether two are the same. *)

val next : Catalog.t -> _ Catalog.work -> Catalog.collection -> Bson.t -> string
(** For a new document with this [_id].
    @raise Query.Refused.Refused if that cannot be one, and if nothing can be written there *)

val find : _ Catalog.work -> Catalog.collection -> Bson.t -> string option
(** Of the document with this [_id]. If they lie by it, that is known without looking whether there is one. *)
