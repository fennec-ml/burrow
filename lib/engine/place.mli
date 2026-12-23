(** Under which key a document lies in the table of its collection, whose order is the natural one: its [_id], or in a capped
    collection a number that counts up.

    {[
      Place.find w c (Bson.int 7) (* where {_id: 7} is, or would be *)
    ]} *)

val by_id : _ Catalog.work -> Catalog.collection -> bool

val next : Catalog.t -> _ Catalog.work -> Catalog.collection -> Bson.t -> string
(** For a new document with this [_id].
    @raise Query.Refused.Refused if that cannot be one, and if nothing can be written there *)

val find : _ Catalog.work -> Catalog.collection -> Bson.t -> string option
(** Of the document with this [_id]. If they lie by it, that is known without looking whether there is one. *)

val ids : Query.Key.spec
(** The index on [_id]. A collection whose documents do not lie by it has it among its indexes, and others need none. *)

val unique : Query.Key.spec -> bool
(** This one is, though its options do not say so. *)

val numbered : int -> string
val number : string -> int
(** The key that a number makes, and back. *)
