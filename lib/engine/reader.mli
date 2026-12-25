(** Runs a query in the {!Way} that was chosen for it. *)

val find : ?most:int -> _ Catalog.work -> Catalog.collection -> Observer.query -> give:(?score:float -> Raw.t -> 'a) -> 'a list
(** In order and within the limits, without the projection. The [score] is there if the query asks how well a document answers its [$text].
    @param most how many documents may be held in memory
    @raise Query.Refused.Refused (292) for more than [most] *)

val found : ?most:int -> _ Catalog.work -> Catalog.collection -> Observer.query -> Raw.t list Seq.t
(** The same in batches, each read when it is asked for, and without scores. *)

val copied : ?most:int -> _ Catalog.work -> Catalog.collection -> Observer.query -> Bson.t Seq.t
(** The same for who goes through them once: all are copied now, and each is made when it is asked for, whether the transaction has ended by then or not. *)

val all : ?most:int -> _ Catalog.work -> Catalog.collection -> Observer.query -> Bson.t list
(** What it finds, as its projection wants it. In a time series these are the measurements, and not the buckets as in the others. *)

type rest
(** What of a query has not been read yet. It holds no transaction. *)

val held : rest -> int
(** The bytes that this takes in memory, more or less. *)

val next_into :
  ?most:int -> ?tail:bool -> ?writing:bool -> _ Catalog.work -> Catalog.collection -> Observer.query -> from:rest option -> docs:int ->
  put:(?score:float -> Raw.t list -> most:int -> int) -> rest option
(** The next [docs], or fewer if there is no room for more: each that comes is given to [put], see {!take}. A document comes as it is now, and one that does
    not match any more is left out.
    @param tail there is always a rest, but for a collection that is empty to begin with: what is written later. The query asks for the
    natural order then
    @param writing the documents of one part are changed or removed, in the same transaction, before the next one is read. None of them
    comes twice then, although an index can have it in another place
    @raise Query.Refused.Refused (136) if the last document that was read is gone from a capped collection *)

val next :
  ?most:int -> ?writing:bool -> _ Catalog.work -> Catalog.collection -> Observer.query -> from:rest option -> docs:int -> bytes:int ->
  give:(?score:float -> Raw.t -> 'a) -> size:('a -> int) -> 'a list * rest option
(** The same as a list, of no more than so many [bytes] but for the first one. *)

val next_measured :
  ?most:int -> ?only:string list -> _ Catalog.work -> Catalog.collection -> Kind.series -> Observer.query -> from:rest option -> docs:int ->
  bytes:int -> string list * rest option
(** The next measurements of a time series, encoded and as the projection wants them.
    @param only for who asks for no more than what is at these paths, if there is no projection *)

val next_raw :
  _ Catalog.work -> Catalog.collection -> Kind.series -> Observer.query -> from:rest option -> docs:int -> bytes:int -> Bson.t list * rest option
(** The next buckets of a time series as a [mongod] has them, see {!Raw_bucket}. It can be a few more than [docs]. The query asks for all, in
    the natural order. *)

type 'it taken = { count : int; last : 'it option; more : 'it list Seq.t option  (** what was not taken, if there may be something *) }

val take : docs:int -> put:('it list -> most:int -> int) -> 'it list Seq.t -> 'it taken
(** The first of what comes in batches. [put] takes some of a batch, from its beginning and no more than [most], and says how many: none, if there is no room
    for another one. The first of all has to have room. *)

type 'a listed

val nothing_listed : unit -> 'a listed
val list : 'a listed -> bytes:int -> give:('it -> 'a) -> size:('a -> int) -> 'it list -> most:int -> int
(** To be given to {!take}: puts them there as [give] makes them, until they have more than so many [bytes]. *)

val all_listed : 'a listed -> 'a list

val with_beside : ?only:string list -> Observer.query -> ?score:float -> Raw.t -> Bson.t
(** The document, with what lies beside it if this query asks for that, see {!Query.Scored}. *)

val project : ?keep:bool -> ?only:string list -> Observer.query -> ?score:float -> Raw.t -> Bson.t
(** @param keep what lies beside it stays there, as with {!with_beside}
    @param only for who asks for no more than what is at these paths, if there is no projection *)

val is_whole : Observer.query -> bool
(** Whether the documents are shown as they are. *)

val encode : Observer.query -> ?score:float -> Raw.t -> string
(** What {!project} gives, as BSON. *)

val count : _ Catalog.work -> Catalog.collection -> ?most:int -> Query.Matcher.t -> int
(** @param most counts no further than that *)

val distinct : _ Catalog.work -> Catalog.collection -> ?collation:Query.Collation.t -> Query.Matcher.t -> string -> Bson.t list

val few : int ref
(** With no more documents than these, if they are not large, a [distinct] and a [$group] go from one to the next in OCaml, since it takes as long to begin
    a calculation in C. For a test of C it is 0. *)

val alike : _ Catalog.work -> Catalog.collection -> Catalog.index -> bytes:int -> Bson.t list list * bool
(** The [_id]s of documents that have a key of the index together, key by key, until they take so many bytes; and whether these are all. *)

val weight : _ Catalog.work -> Catalog.collection -> int * bool
(** The bytes of all documents by themselves, and whether that is exact: of more than a hundred thousand the first are weighed,
    and the others taken to be like them. *)

val get : _ Catalog.work -> Catalog.collection -> Bson.t -> give:(Raw.t -> 'a) -> 'a option
(** The document with this [_id]. *)

val indexes : _ Catalog.work -> Catalog.collection -> Query.Key.spec list
(** Those that can be asked, without the one of [_id]. *)

val aggregate :
  ?most:int -> ?is_part:bool -> vars:Query.Vars.t -> ?conditions:Bson.t list -> ?sort:Bson.t -> ?into:Query.Output.writing -> ?written:(Raw.t list -> unit) ->
  _ Catalog.work -> Catalog.collection -> Query.Aggregate.t -> Bson.t list
(** [$lookup] and its like read the other collections, and views, in the same transaction, and with their indexes.
    @param is_part it belongs to a stage of another one, whose own stages are those that an {!Effort} counts
    @param vars those that the pipeline was compiled with, see {!Views.vars}
    @param conditions what the documents have to meet before anything else
    @param sort the order in which the documents come if the pipeline begins with none, [{$natural: -1}]
    @param into takes what comes out while there is still more to be read, so that nothing is in the list. In this transaction it must not
    write into what is read, nor may that have been written before: the documents are read where they lie
    @param written takes them in batches, if they come out of C as bytes. Then nothing is in the list, and the next batch is where the last one was *)

val first : ?unique:(unit -> bool) -> vars:Query.Vars.t -> ?sort:Bson.t -> Query.Aggregate.find -> Observer.query
(** What {!aggregate} begins with.
    @param unique as for {!Observer.query} *)

val aggregate_over : ?most:int -> ?into:Query.Output.writing -> _ Catalog.work -> Bson.t Seq.t -> Query.Aggregate.t -> Bson.t list
(** The same over documents that are in no collection. *)

val plan :
  _ Catalog.work -> Catalog.collection -> ?single:Query.Grouping.single -> ?wanted:Query.Calculation.wanted -> Observer.query ->
  Query.Plan.about Query.Plan.t option
(** How a query would be followed, and [None] in a collection that has had no documents yet. That of a time series asks its buckets.
    @param single one document of each group is enough
    @param wanted what is done with the documents, if that can be done without them *)

val plan_facets :
  _ Catalog.work -> Catalog.collection -> vars:Query.Vars.t -> find:Query.Aggregate.find -> Observer.query -> Query.Aggregate.facets ->
  Query.Plan.about Query.Plan.t option
(** The same for the parts of a [$facet], behind this [find]: how those are read that several of them share, or else how the first part is answered. *)

val explain : _ Catalog.work -> Catalog.collection -> Observer.query -> Bson.t
