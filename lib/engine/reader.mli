(** Runs a query on what {!Plan} chose. *)

val on_scan : (string -> selector:Bson.t -> unit) ref
(** Told of a query that looks at every document to find some of them. *)

val find : ?most:int -> _ Catalog.work -> Catalog.collection -> Observer.query -> give:(Raw.t -> 'a) -> 'a list
(** In order and within the limits, without the projection.
    @param most how many documents may be held in memory
    @raise Query.Refused.Refused (292) for more than [most] *)

type rest
(** What of a query has not been read yet. It holds no transaction, and little memory. *)

val next :
  ?most:int -> _ Catalog.work -> Catalog.collection -> Observer.query -> from:rest option -> docs:int -> bytes:int ->
  give:(Raw.t -> 'a) -> size:('a -> int) -> 'a list * rest option
(** The next [docs], at least one, or fewer if they have more than [bytes]. A document comes as it is now, and one that does
    not match any more is left out. *)

val project : Observer.query -> Raw.t -> Bson.t
val count : _ Catalog.work -> Catalog.collection -> Query.Matcher.t -> int
val distinct : _ Catalog.work -> Catalog.collection -> Query.Matcher.t -> string -> Bson.t list
val get : _ Catalog.work -> Catalog.collection -> Bson.t -> Bson.t option

val weight : _ Catalog.work -> Catalog.collection -> int * bool
(** The bytes of all documents by themselves, and whether that is exact: of more than a hundred thousand the first are weighed,
    and the others taken to be like them. *)

val aggregate : ?most:int -> ?vars:Query.Expr.vars -> _ Catalog.work -> Catalog.t -> Catalog.collection -> Query.Aggregate.t -> Bson.t list
(** Without [$out] and [$merge], which {!Write.output} is for. [$lookup] and its like read the other collections in the same
    transaction, and with their indexes. *)

val aggregate_over : ?most:int -> _ Catalog.work -> Catalog.t -> Bson.t Seq.t -> Query.Aggregate.t -> Bson.t list
(** The same over documents that are in no collection. *)

val explain : _ Catalog.work -> Catalog.collection -> Observer.query -> Bson.t
