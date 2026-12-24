(** How a query finds its documents on disk: the plan that {!Query.Plan} makes from the indexes of the collection, and who wants to know
    what it takes to follow it. *)

type plan = Catalog.index Query.Plan.t
type t = { plan : plan; look : Effort.look option }

val on_scan : (string -> selector:Bson.t -> unit) ref
(** Told of every query that looks at a whole collection to find some of it. *)

val plan : _ Catalog.work -> Catalog.collection -> Store.db -> Query.Matcher.t -> Query.Sorter.t -> reading:bool -> wanted:int -> plan
(** See {!Query.Plan.choose}. If the work names an index it goes through that one.
    One of columns leaves it all documents.
    @raise Query.Refused.Refused (2) if there is no such index *)

val choose : _ Catalog.work -> Catalog.collection -> Store.db -> Query.Matcher.t -> Query.Sorter.t -> reading:bool -> wanted:int -> t
(** A plan that is followed now. *)

val followed : _ Catalog.work -> Catalog.collection -> Query.Matcher.t -> plan -> t
(** The same for one that was made by {!plan}. *)

val one_of_each :
  _ Catalog.work -> Catalog.collection -> Store.db -> ?collation:Query.Collation.t -> ?most:int -> Query.Matcher.t -> Query.Grouping.single -> other:plan ->
  plan option
(** See {!Query.Plan.one_of_each}. *)

val costs : Query.Plan.costs
(** Of a collection that is no time series. *)

val to_read : ?wanted:int -> _ Catalog.work -> Catalog.collection -> Store.db -> plan -> int
(** See {!Query.Plan.to_read}. *)

val expected : _ Catalog.work -> Store.db -> plan -> int
(** About how many entries or records it leads to. *)

type weight = { found : int Lazy.t; takes : int Lazy.t }

val weight : ?wanted:int -> _ Catalog.work -> Catalog.collection -> Store.db -> plan -> weight
(** {!expected} and {!to_read}, for who asks for them several times. With many ranges each is a lot of work. *)

val again : _ Catalog.work -> Catalog.collection -> plan -> t
(** To go on with a plan that was made before. *)

val instead : _ Catalog.work -> t -> plan -> t
(** The other plan, for this one has not led to enough. *)

val toward : _ Catalog.work -> Catalog.collection -> Store.db -> index:string -> Query.Matcher.t -> t
(** From near to far through this index, for who has begun with it.
    @raise Query.Refused.Refused (175) if it is not there any more *)

val shown : plan -> Query.Plan.about Query.Plan.t
val explain : _ Catalog.work -> Catalog.collection -> Store.db -> plan -> Bson.t

(** {2 Following it} *)

val one_id : t -> string option
(** The key of the one document that it is about. *)

val group : Catalog.index Query.Plan.scan -> string -> string
(** What an entry has in common with those among which the scan goes the other way, and all of it if it does not turn. *)

val in_order : Catalog.index Query.Plan.scan -> string -> string -> int
(** Which of two entries the scan comes to first. *)

val whole : plan -> int
(** Keys that are as long as that may have lost their end, see {!Burrow_raw.Scan.how}. *)

val scan : _ Catalog.work -> Store.db -> ?at_once:int -> t -> Burrow_raw.Scan.t * (unit -> unit)
(** What it leads to, see {!Store.scan}. *)

val test : t -> Query.Matcher.t -> Query.Selector.test option
(** What is to be asked of the documents that a scan leads to, or nothing if they are those that match. *)

val nearest :
  _ Catalog.work -> Store.db -> at_once:int -> ?behind:float * string -> t -> Catalog.index Query.Plan.nearest -> Query.Geo.centre ->
  Burrow_raw.Near.t * (unit -> unit)
(** @param behind the last document that somebody has, see {!Burrow_raw.Near.way} *)

val passed : t -> int -> documents:int -> unit
(** So many entries of its only run were read, and so many documents were looked up, by whoever goes through them in another way than {!scan}. *)

val by_key : t -> found:bool -> unit
(** That document was looked up. *)

val fetched : t -> int -> unit
(** So many more documents were looked up behind the scan, by whoever has sorted its entries. *)

val asked_again : t -> int -> unit
(** It was followed so many more times. *)

val matched : t -> int -> unit
(** So many more were what is looked for. *)
