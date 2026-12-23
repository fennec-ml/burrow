(** Changes to documents, with their indexes and the log. What is refused is refused before anything is written, except by an
    update of several documents: there the ones before it have changed, and the transaction has to be given up. *)

type t = { catalog : Catalog.t; log : Oplog.t }
type work = [ `W ] Catalog.work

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

val update :
  t -> work -> Catalog.collection -> multi:bool -> upsert:bool -> ?sort:Bson.t -> ?filters:Bson.t list -> ?vars:Query.Expr.vars ->
  ?make_id:(unit -> Bson.t) -> Bson.t -> Bson.t -> updated

val remove : t -> work -> Catalog.collection -> multi:bool -> ?vars:Query.Expr.vars -> Bson.t -> int

val find_and_modify :
  t -> work -> Catalog.collection -> Observer.query -> upsert:bool -> ?filters:Bson.t list -> ?vars:Query.Expr.vars ->
  ?make_id:(unit -> Bson.t) -> [ `Remove | `Update of Bson.t ] -> Bson.t option * Bson.t option * updated
(** The first document of the query, before and after. *)

val output : t -> work -> Query.Output.t -> Bson.t list -> unit
(** What comes out of a pipeline into the collection that its last stage names. *)

val make_room : t -> work -> Catalog.collection -> unit
(** The oldest documents go from a capped collection that has more than it may. *)

val replay : t -> work -> Oplog.entry -> unit
(** Of a document, not a command; without the checks, which it has passed where it was written. *)

val fill : t -> work -> Catalog.collection -> Catalog.index -> from:string -> most:int -> string option
(** Gives an index entries for documents that are there already, and says where to go on. *)

val enter_again : t -> work -> Catalog.collection -> Catalog.index -> string -> unit
(** The entries of the document with this key, some or all of which may be there. *)

(** {2 Piece by piece}

    For {!Packing}, which writes the buckets of a time series. *)

type found = { key : string;  (** it lies under this one *) doc : Bson.t; size : int }
(** A document that is there. *)

val found : Raw.t -> found
val delete : t -> work -> Catalog.collection -> found -> unit

type moves
(** What the indexes lose and gain by one document. *)

val moves : work -> Catalog.collection -> check:bool -> id:string -> ?before:Bson.t -> ?after:Bson.t -> unit -> moves
(** Writes nothing, and refuses what an index does not take. [id] is the key that the document lies under.
    @param check whether it may be a duplicate *)

val move : t -> work -> Catalog.collection -> id:string -> moves -> unit

val is_logged : t -> Catalog.collection -> bool
val log : t -> work -> Catalog.collection -> id:Bson.t -> ?was:Bson.t -> Oplog.what -> unit

(** {2 For indexes} *)

val has_twice : work -> Catalog.collection -> Catalog.index -> key:string -> id:string -> 'a
(** @raise Query.Refused.Refused as the document that was there before does. *)
