(** Changes to documents, with their indexes and the log. What is refused is refused before anything is written, except by an
    update of several documents: there the ones before it have changed, and the transaction has to be given up. *)

type t = { catalog : Catalog.t; log : Oplog.t }
type work = [ `W ] Catalog.work

type updated = { matched : int; modified : int; upserted : Bson.t option  (** the id of a new document *) }

val command : t -> work -> string -> string -> Bson.t -> unit
(** What changes the catalog, by the name of the collection. It is in the log for replicas and change streams. *)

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

val changed : work -> Catalog.collection -> ?before:Bson.t -> ?after:Bson.t -> unit -> unit
(** For its observers, who hear of it when it is committed. All of the above do it themselves. *)

val fill : t -> work -> Catalog.collection -> Catalog.index -> from:string -> most:int -> string option
(** Gives an index entries for documents that are there already, and says where to go on. *)
