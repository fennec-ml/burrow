(** An index that a client wants to be used.

    Burrow chooses by itself, and what is found is the same. But a name that no index has is refused as by MongoDB; what is
    looked for in a [sparse] or [partial] index is only found if it is in there; and it comes in the order of the index. *)

open Burrow

val check : Bson.t option -> unit
(** @raise Query.Refused.Refused (9) for what can be no hint *)

val within : ?tx:Engine.session -> Engine.collection -> Bson.t option -> Bson.t -> Bson.t
(** The selector, with what the index asks of a document besides.
    @raise Query.Refused.Refused (2) if there is no such index *)

val order : ?tx:Engine.session -> Engine.collection option -> Bson.t option -> Bson.t -> Bson.t
(** The sort. Without one it is that of the index, or [{$natural: 1}] if that is the hint.
    @raise Query.Refused.Refused *)

val is_natural : Bson.t -> bool
(** Whether a hint or a sort names no fields but the order in which the documents lie. *)
