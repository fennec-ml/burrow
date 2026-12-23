(** How safe a write is to be before it is answered, as clients say it: [{w: "majority", j: true}]. *)

type t = { w : Bson.t option; wtimeout : int; durable : bool  (** it waits for the disk *) }

val fields : Fields.t

val read : alone:bool -> Bson.t -> t
(** @param alone the server is no member of a replica set
    @raise Query.Refused.Refused *)

val unsatisfied : t -> (int * string) option
(** What needs members that there are not is written all the same, and the client is told this. *)
