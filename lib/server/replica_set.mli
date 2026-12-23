(** The endpoint as the only member of a replica set.

    Libraries as Mongoose, Prisma and Meteor use transactions and change streams only with a replica set, and many programs
    are configured for one. *)

type t = {
  name : string;
  host : string option;  (** what clients are told to connect to *)
  election : Bson.t;  (** by which they know who was elected last *)
  id : Bson.t;
  began : float;
}

val make : ?host:string -> string -> t
val term : int

val host : t -> reached:string -> string
(** Without a name of its own it is what the client reached it by. *)
