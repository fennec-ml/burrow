(** [renameCollection] from one database into another. *)

open Burrow

val move : Ask.t -> Engine.t -> Engine.collection -> into:Ask.t * string -> replace:bool -> unit
(** With its options, documents and indexes. They are all in the other database before they go from this one, and nobody writes
    here meanwhile, so that whatever happens nothing is lost.
    @param into is asked of the other database, for a collection with this name
    @raise Query.Refused.Refused (48) if there is one already, and it is not to be replaced *)
