(** Collections that are more than a name begin here, with their options, in an open transaction.

    {[
      Creation.collection t w c ~validation (Kind.capped 1_000_000)
    ]} *)

val options : _ Catalog.work -> Catalog.collection -> Bson.t
(** Those it has, as [create] takes them. *)

val check : Write.t -> _ Catalog.work -> Catalog.collection -> Kind.t -> unit
(** Whether there can be a view of this kind, which others may be above of.
    @raise Query.Refused.Refused *)

val collection : Write.t -> Write.work -> Catalog.collection -> ?validation:Validation.t -> ?images:bool -> Kind.t -> unit
(** One that is not there, with the index that its kind has from the beginning. *)

val quietly : Write.t -> Write.work -> Catalog.collection -> Validation.t option -> images:bool -> Kind.t -> unit
(** The same, and the log has it already. *)

val series : Write.t -> Write.work -> Catalog.collection -> Bson.t -> unit
(** For a pipeline that writes into a time series with these options: it is made, or has to be one with the same.
    @raise Query.Refused.Refused *)

val uuid_value : string -> Bson.t
