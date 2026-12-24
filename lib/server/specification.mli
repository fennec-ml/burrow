(** What a client says an index shall be, read as MongoDB reads it: of several mistakes the same one is told, in the same words.

    {[
      let checked = List.map (Specification.check c ~strict:false) documents in
      Engine.create_indexes e c (List.filter_map (Specification.index c ~is_there:true ~usual:None) checked)
    ]} *)

open Burrow

type checked

val check : Engine.collection -> strict:bool -> Bson.t -> checked
(** Whether each field can say what it says. This is asked of all indexes before the first is looked at more closely.
    @param strict whether the client keeps to {!Stable}
    @raise Query.Refused.Refused *)

val index : Engine.collection -> is_there:bool -> usual:Query.Collation.t option -> checked -> Query.Key.spec option
(** [None] for the index on [_id], and for the clustered one of a collection that has one.
    @param is_there whether the collection is
    @param usual the collation of the collection
    @raise Query.Refused.Refused *)

val check_first : usual:Query.Collation.t option -> Bson.t -> unit
(** What a command says of the first index of a new collection with this collation: it can be no other.
    @raise Query.Refused.Refused *)

val only_known : Bson.t -> Bson.t
(** Without the fields that MongoDB does not know. *)

val check_engines : Bson.t -> unit
(** [{wiredTiger: {...}}], which means nothing here.
    @raise Query.Refused.Refused (72) for another engine *)

val told : Engine.collection -> Query.Key.spec -> Bson.t
(** As a refusal has it: that of a time series as MongoDB has it for the buckets. *)
