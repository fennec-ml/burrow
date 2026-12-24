(** An index on [{"$**": "columnstore"}]: of all documents the values of some fields, side by side. Nobody finds a document with it, but who counts, groups or
    adds up need not read the documents. The [wildcardProjection] names its fields: that is an option which every driver knows. *)

val is_one : (string * Bson.t) list -> bool
(** Whether these are the keys of one, right or wrong. *)

val check : (string * Bson.t) list -> (string * Bson.t) list -> (string * Bson.t) list
(** Of its keys and what was said of it the option with its fields.
    @raise Refused.Refused if this is wrong or missing, or the keys are others *)

val paths : (string * Bson.t) list -> Path.t array
(** The fields, from what {!check} has given, in an order that does not depend on how they were named. *)
