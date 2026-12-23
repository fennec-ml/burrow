(** What counts for a client that does not say how safe a write is to be, or what it wants to read: [setDefaultRWConcern].

    A server by itself has none. In a replica set a write is safe from a power failure, unless someone says otherwise. *)

type t

val none : t
(** Of a server that is alone. *)

val usual : t
(** Of a replica set. *)

val write : t -> Write_concern.t option

val change : t -> write:Bson.t option -> read:Bson.t option -> at:Bson.t -> t
(** @param at the time of the replica set
    @raise Query.Refused.Refused for what cannot be a default *)

val document : t -> Bson.t option
(** As it is written down, if somebody has changed it. *)

val of_document : Bson.t -> t

val id : Bson.t
(** By which it is found among others. *)

val shown : t -> (string * Bson.t) list
