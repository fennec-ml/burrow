(** An index that a client wants to be used.

    Burrow chooses by itself, and what is found is the same. But a name that no index has is refused as by MongoDB; and what is
    looked for in a [sparse] or [partial] index is only found if it is in there. *)

open Burrow

val check : Bson.t option -> unit
(** @raise Query.Refused.Refused (9) for what can be no hint *)

val within : ?tx:Engine.session -> Engine.collection -> Bson.t option -> Bson.t -> Bson.t
(** The selector, with what the index asks of a document besides.
    @raise Query.Refused.Refused (2) if there is no such index *)

val order : Bson.t option -> Bson.t -> Bson.t
(** The sort, where [$natural] stands for the order in which the documents lie. *)
