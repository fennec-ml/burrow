(** Changes to the measurements of a time series, which are changes to its buckets. What MongoDB does not do with one is refused as it
    does it.

    {[
      Packing.insert t w c series (Bson.doc [ ("t", Date now); ("sensor", Int 7); ("v", Float 20.5) ])
    ]} *)

val insert : Write.t -> Write.work -> Catalog.collection -> Kind.series -> Bson.t -> Bson.t
(** Its id, or null if it has none. It is written together with others that come in the same transaction, and before anybody reads the
    collection there. *)

val insert_raw : Write.t -> Write.work -> Catalog.collection -> Kind.series -> Bson.t -> unit
(** All measurements of a {!Raw_bucket}.
    @raise Query.Refused.Refused (11000) if it is there already *)

val remove : Write.t -> Write.work -> Catalog.collection -> Kind.series -> multi:bool -> Query.Matcher.t -> int
(** How many it were. *)

val update :
  Write.t -> Write.work -> Catalog.collection -> Kind.series -> multi:bool -> upsert:bool -> ?filters:Bson.t list -> vars:Query.Vars.t -> Bson.t ->
  Bson.t -> Write.updated
(** All those that are about the meta alone: what it asks, and what it changes. *)

val find_and_modify :
  Write.t -> Write.work -> Catalog.collection -> Kind.series -> Observer.query -> [ `Remove | `Update of Bson.t ] -> Bson.t option * Bson.t option * Write.updated
(** As {!Write.find_and_modify}; it can only remove. *)

val expire : Write.t -> Write.work -> Catalog.collection -> Kind.series -> before:int64 -> ?of_these:Bson.t -> unit -> int * bool
(** Some of the buckets go that have nothing but older measurements, which match: how many measurements it were, and whether no other
    bucket is left to go. *)

val refuse_arrays : _ Catalog.work -> Catalog.collection -> Kind.series -> Query.Key.spec -> unit
(** There can be no index on a field of the measurements that has an array in one of them.
    @raise Query.Refused.Refused (5930501) *)
