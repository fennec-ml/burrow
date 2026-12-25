(** What [$jsonSchema] asks of a document.

    {[
      let has_a_name = Query.Json_schema.compile (Bson.doc [ ("required", Bson.array [ Bson.str "name" ]) ]) in
      has_a_name (Bson.doc [ ("name", Bson.str "Ada") ])
    ]} *)

val compile : Bson.t -> Schema.test
(** @raise Refused.Refused for keywords and types that MongoDB does not know *)

val reads : Bson.t -> string list option
(** The fields of a document that it asks about, or [None] if that is all of them. *)
