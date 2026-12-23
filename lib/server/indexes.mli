(** The indexes of a collection: [createIndexes], [listIndexes], [dropIndexes]. *)

open Burrow

val on_id : Engine.collection -> Bson.t list
(** The one on [_id], which all have but views and time series. *)

val described : Engine.collection -> Bson.t list
(** All of them, that one first, and also those that are being built. *)

val unfinished : Engine.collection -> string list
(** The names of these. *)

val create_fields : (string * Fields.kind) list
val create : Ask.t -> Answer.t

val collation : usual:Query.Collation.t option -> Bson.t -> Query.Collation.t option
(** That of an index with this description, which is the usual one if it says none.
    @raise Query.Refused.Refused *)

val check_storage : Bson.t -> unit
(** [{wiredTiger: {...}}], which means nothing here.
    @raise Query.Refused.Refused (72) for another engine *)

val check_on_id : Bson.t -> usual:Query.Collation.t option -> Bson.t -> unit
(** What a command says of the first index of a new collection with this collation: nothing can be said of it.
    @raise Query.Refused.Refused *)

val list_fields : (string * Fields.kind) list
val list : Ask.t -> Answer.t

val search : Ask.t -> 'a
(** 31082, for those of Atlas Search. *)

val drop_fields : (string * Fields.kind) list
val drop : Ask.t -> Answer.t

val change_fields : Fields.t

val change : Ask.t -> Engine.collection -> Bson.t -> (string * Bson.t) list * (string * Bson.t) list
(** What [collMod] says about one: the options for {!Burrow.Engine.modify}, and what to answer when that is done.
    @raise Query.Refused.Refused *)

val check_unlike : Engine.t -> Engine.collection -> (string * Bson.t) list -> unit
(** Whether one that becomes unique with these options can be so.
    @raise Answer.Failed (359) with the [_id]s of the documents that are in the way *)
