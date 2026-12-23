(** Runs a query on what {!Plan} chose. *)

val on_scan : (string -> selector:Bson.t -> unit) ref
(** Told of a query that looks at every document to find some of them. *)

type found
(** A document as it is on disk, decoded when it is asked for. *)

val document : found -> Bson.t
val encoded : found -> string

val find : ?most:int -> _ Catalog.work -> Catalog.collection -> Observer.query -> found Seq.t
(** In order and within the limits, but without the projection. To be consumed once, within the transaction.
    @param most how many documents may be held in memory
    @raise Query.Refused.Refused (292) for more than [most] *)

type rest
(** What of a query has not been read yet. It holds no transaction, and little memory. *)

val next :
  ?most:int -> _ Catalog.work -> Catalog.collection -> Observer.query -> from:rest option -> docs:int -> bytes:int ->
  give:(found -> 'a) -> size:('a -> int) -> 'a list * rest option
(** The next [docs], at least one, or fewer if they have more than [bytes]. A document comes as it is now, and one that does
    not match any more is left out. *)

val project : Observer.query -> found -> Bson.t
val count : _ Catalog.work -> Catalog.collection -> Query.Matcher.t -> int
val distinct : _ Catalog.work -> Catalog.collection -> Query.Matcher.t -> string -> Bson.t list
val get : _ Catalog.work -> Catalog.collection -> Bson.t -> Bson.t option

val aggregate : ?most:int -> ?vars:Query.Expr.vars -> _ Catalog.work -> Catalog.t -> Catalog.collection -> Bson.t list -> Bson.t list
(** Without [$out] and [$merge], which {!Write.output} is for. [$lookup] and its like read the other collections in the same
    transaction, and with their indexes. *)

val explain : _ Catalog.work -> Catalog.collection -> Observer.query -> Bson.t
