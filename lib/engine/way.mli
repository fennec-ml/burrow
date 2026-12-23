(** How a query finds its documents on disk: the plan that {!Query.Plan} makes from the indexes of the collection, and who wants to know
    what it takes to follow it. *)

type plan = Catalog.index Query.Plan.t
type t = { plan : plan; look : Effort.look option }

val on_scan : (string -> selector:Bson.t -> unit) ref
(** Told of every query that looks at a whole collection to find some of it. *)

val plan : _ Catalog.work -> Catalog.collection -> Store.db -> Query.Matcher.t -> Query.Sorter.t -> reading:bool -> wanted:int -> plan
(** See {!Query.Plan.choose}. If the work names an index it goes through that one.
    @raise Query.Refused.Refused (2) if there is no such index *)

val choose : _ Catalog.work -> Catalog.collection -> Store.db -> Query.Matcher.t -> Query.Sorter.t -> reading:bool -> wanted:int -> t
(** A plan that is followed now. *)

val again : _ Catalog.work -> Catalog.collection -> plan -> t
(** To go on with a plan that was made before. *)

val instead : _ Catalog.work -> t -> plan -> t
(** The other plan, for this one has not led to enough. *)

val within : (Catalog.index Query.Plan.scan -> Query.Plan.range) -> plan -> plan
(** What of it lies in this range of the keys as well. *)

val shown : plan -> Query.Plan.about Query.Plan.t
val explain : _ Catalog.work -> Catalog.collection -> Store.db -> plan -> Bson.t

(** {2 Following it} *)

val one_id : t -> string option
(** The key of the one document that it is about. *)

val scan : _ Store.txn -> Store.db -> ?at_once:int -> t -> Burrow_raw.Scan.t * (unit -> unit)
(** What it leads to, see {!Store.scan}. *)

val nearest : _ Store.txn -> Store.db -> at_once:int -> t -> Catalog.index Query.Plan.nearest -> Query.Geo.centre -> Burrow_raw.Near.t * (unit -> unit)

val by_key : t -> found:bool -> unit
(** That document was looked up. *)

val matched : t -> int -> unit
(** So many more were what is looked for. *)
