(** The endpoint as the only member of a replica set.

    Libraries as Mongoose, Prisma and Meteor use transactions and change streams only with a replica set, and many programs
    are configured for one. *)

type t = {
  name : string;
  election : Bson.t;  (** by which they know who was elected last *)
  began : float;
  mutable configuration : Configuration.t option;  (** none before someone has begun the set, though it can be used like one that was *)
}

val make : ?host:string -> ?begun:bool -> string -> t
(** @param host see {!Configuration.usual}
    @param begun is false if someone is to do it with [rs.initiate()] (yes, if not said) *)

val term : int
val host : t -> reached:string -> string
val version : t -> int
