(** Changes to documents, with their indexes and the log. What is refused is refused before anything is written, except by an
    update of several documents: there the ones before it have changed, and the transaction has to be given up. *)

type t = { store : Store.t; catalog : Catalog.t; log : Oplog.t; notes : Store.db Lazy.t  (** see [Engine.note] *) }
type work = [ `W ] Catalog.work

val open_ : ?log:Oplog.reach -> bell:Bell.t -> Store.t -> t
(** What a database has beside its collections, which is made in one that is new. No other process is waited for but then.
    @param log see {!Oplog.make}
    @raise Catalog.Other_format *)

type updated = { matched : int; modified : int; upserted : Bson.t option  (** the id of a new document *) }

val uuid : work -> Catalog.collection -> string
(** As the log has it: views and time series have none there. *)

val command : t -> work -> Catalog.collection -> (string * Bson.t) list -> unit
(** Puts what changes the catalog into the log, for replicas and change streams. *)

val command_for_all : t -> work -> (string * Bson.t) list -> unit
(** The same for what is not about one collection. *)

val records : t -> work -> Catalog.collection -> Store.db
(** Where its documents are. A collection begins with this. *)

val insert : t -> work -> Catalog.collection -> ?make_id:(unit -> Bson.t) -> Bson.t -> Bson.t
(** Its id, made here if it has none. *)

val insert_arranged : t -> work -> Catalog.collection -> string -> unit
(** One that {!Sent.arranged} has given back. *)

val update :
  t -> work -> Catalog.collection -> multi:bool -> upsert:bool -> ?sort:Bson.t -> ?filters:Bson.t list -> ?vars:Query.Vars.t ->
  ?make_id:(unit -> Bson.t) -> Bson.t -> Bson.t -> updated

val remove : t -> work -> Catalog.collection -> multi:bool -> ?vars:Query.Vars.t -> Bson.t -> int

val find_and_modify :
  t -> work -> Catalog.collection -> Observer.query -> upsert:bool -> ?filters:Bson.t list -> ?vars:Query.Vars.t ->
  ?make_id:(unit -> Bson.t) -> [ `Remove | `Update of Bson.t ] -> Bson.t option * Bson.t option * updated
(** The first document of the query, before and after, both with the score that it was found with if the query asks for that. *)

val merge : t -> work -> Catalog.collection -> Query.Output.merging -> Query.Output.writing
(** What comes out of a pipeline goes into the collection that its last stage names. *)

val make_room : t -> work -> Catalog.collection -> unit
(** The oldest documents go from a capped collection that has more than it may. *)

val replay : t -> work -> Oplog.entry -> unit
(** Of a document, not a command; without the checks, which it has passed where it was written. *)

type copy = { size : int; encoded : string Lazy.t; bson : Bson.t Lazy.t }
(** A document that lies somewhere else. *)

val copy_of : Raw.t -> copy

val put_in_place : t -> work -> Catalog.collection -> key:string -> ?rows:Measured.t Lazy.t -> copy option -> copy option -> Entries.t
(** The collection has the second one under this key from now on, if that is one, and not the first any more. That is all: it is not
    checked, and the log is not told.
    @param rows all by which a bucket has become another *)

(** {2 Piece by piece}

    For {!Packing}, which writes the buckets of a time series. *)

type found = { key : string;  (** it lies under this one *) doc : Bson.t; size : int; score : float option }
(** A document that is there, and how well it answers a [$text]. *)

val found : ?score:float -> Raw.t -> found
val delete : t -> work -> Catalog.collection -> found -> unit
val is_logged : t -> Catalog.collection -> bool
val log : t -> work -> Catalog.collection -> id:Bson.t -> ?was:Bson.t -> Oplog.what -> unit
