(** What is done to whole collections, in a transaction that has the catalog to itself, and what the log says of it.

    {[
      let t = Write.open_ ~bell:(Bell.make ()) store in
      let drafts = Catalog.collection t.catalog "drafts" in
      Collections.create t w drafts None ~images:false Kind.ordinary;
      Collections.rename t w "drafts" ~replace:true (Catalog.collection t.catalog "letters")
    ]} *)

type t = Write.t = { store : Store.t; catalog : Catalog.t; log : Oplog.t; notes : Store.db Lazy.t }
type work = Write.work

val existing : t -> work -> string -> Catalog.collection option
(** Also one that this transaction has made. *)

val create :
  t -> work -> Catalog.collection -> ?uuid:string -> ?collation:Query.Collation.t -> ?storage:Bson.t -> Validation.t option -> images:bool -> Kind.t -> unit
(** One that is there already gets this validation, and keeps its UUID.
    @param uuid if it is known by one already, elsewhere
    @raise Query.Refused.Refused (48) if it is of another kind or has another collation *)

val modify : t -> work -> Catalog.collection -> Bson.t -> unit
(** With options as [collMod] has them. *)

val make_like : t -> work -> Catalog.collection -> unit
(** One that is not there gets the name, the UUID, the options and the indexes of this one, which is of the catalog of a {!Draft}. It has no
    documents yet, and the log is not told. *)

val drop : t -> work -> Catalog.collection -> unit
val drop_all : t -> work -> unit

val rename : t -> work -> string -> replace:bool -> Catalog.collection -> unit
(** The first gets the name of the second.
    @raise Query.Refused.Refused (26) if it is not there, (48) if the other one is and is not to be replaced *)

(** {2 Made anew}

    Under a name of its own, and with the options of the one whose place it then takes. *)

val cap : t -> work -> Catalog.collection -> size:int -> unit
(** The newest documents that fit into so many bytes are all that it has from now on, and it has no more indexes than any other
    capped collection. *)

val fill : t -> work -> ?series:Bson.t -> Catalog.collection -> Query.Output.writing
(** The documents that this takes are all that it has at the end. It keeps its indexes.
    @param series it has to be a time series with these options, and is made if it is not there
    @raise Query.Refused.Refused (17152) if it is capped *)

(** {2 Indexes} *)

val described : Query.Key.spec -> Bson.t

val tell_of_indexes : t -> work -> Catalog.collection -> Query.Key.spec list -> unit
(** That they are there. Whoever builds them does it when they are ready. *)

val drop_index : t -> work -> Catalog.collection -> Query.Key.spec -> unit

val refuse_while_built : _ Catalog.work -> Catalog.collection -> unit
(** What changes the whole of a collection does not go together with an index that is being built.
    @raise Query.Refused.Refused (12587) *)

(** {2 The log} *)

val replay : t -> work -> Oplog.entry -> Bson.t -> unit
(** Does what this command of an entry says, but for the building of indexes, and puts nothing into the log. *)
