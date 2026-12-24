(** Views: a pipeline over a collection, or over another view, that is read as if it were a collection. Whoever reads from one
    puts its own stages behind those of the view, so that all of them are arranged together and an index is found for them.

    {[
      match Views.below w adults with
      | people, stages -> Reader.aggregate w people (Query.Aggregate.compile (stages @ mine))
    ]} *)

val is_one : _ Catalog.work -> Catalog.collection -> bool

val below : _ Catalog.work -> Catalog.collection -> Catalog.collection * Bson.t list
(** The collection at the bottom of a view, and the stages of all the views above it. For a collection that is itself, and none.
    @raise Query.Refused.Refused (165) if there are too many above each other *)

val vars : Kind.t -> Catalog.collection -> Query.Vars.t -> Query.Vars.t
(** For an operation on this collection, which is of this kind now: with its collation, unless another one is said. That of a view is for
    all that is asked of it.
    @raise Query.Refused.Refused (167) for another one there *)

val check_others : ?of_:Catalog.collection -> _ Catalog.work -> Query.Vars.t -> Bson.t list -> unit
(** Whether the views among all that these stages read can be read with this collation, and whether no [$rankFusion] or [$scoreFusion] reads a time series.
    @param of_ what the stages themselves read
    @raise Query.Refused.Refused (167, 10557301, 10787901) *)

val all_read : _ Catalog.work -> string list -> string list
(** These collections and, for the views among them, all that those are made of. *)

val check : _ Catalog.work -> ?shown:(string -> string) -> ?collation:Query.Collation.t -> string -> Kind.view -> unit
(** Whether there can be such a view with this name.
    @param shown the names of collections in what is refused
    @raise Query.Refused.Refused if its pipeline is none for a view (167 if it writes), if a view that it reads or that reads it has another
    collation (167), if it comes back to itself (5), and if it is the 21st above each other (165) *)

val refuse : _ Catalog.work -> Catalog.collection -> unit
(** To be called before something is done to a collection that cannot be done to a view.
    @raise Query.Refused.Refused (166) *)

val refuse_to_observe : _ Catalog.work -> Catalog.collection -> unit
(** Neither a view nor a time series tells what changes in it. *)
