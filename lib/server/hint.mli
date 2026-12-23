(** An index that a client wants to be used, by its name or by its keys, or none: [{$natural: 1}].

    What is looked for in a [sparse] or [partial] index is only found if it is in there. *)

open Burrow

val check : Bson.t option -> unit
(** @raise Query.Refused.Refused (9) for what can be no hint *)

val name : ?tx:Engine.session -> Engine.collection -> Bson.t option -> string option
(** Of the index, if one is wanted.
    @raise Query.Refused.Refused if there is no such index (2), or several have these keys (27) *)

val keys : Bson.t -> Bson.t option * Bson.t option
(** The [min] and [max] of a command, between which it looks in that index.
    @raise Query.Refused.Refused (51176) if they have different fields *)

val within : ?tx:Engine.session -> Engine.collection -> Bson.t option -> Bson.t -> Bson.t
(** The selector, with what a wildcard index asks of a document besides: that has no entries here, which would say it.
    @raise Query.Refused.Refused (2) if there is no such index *)

val order : Bson.t option -> Bson.t -> Bson.t
(** The sort, which is [{$natural: 1}] if there is none and that is the hint.
    @raise Query.Refused.Refused *)

val is_natural : Bson.t -> bool
(** Whether a hint or a sort names no fields but the order in which the documents lie. *)
