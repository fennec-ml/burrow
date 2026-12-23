(** What the server writes down of itself, each thing in the collection where a mongod has it.

    {[ Kept.write server ("local", "system.replset") ~instead_of:(Bson.doc []) configuration ]} *)

val find : Server.t -> string * string -> Bson.t -> Bson.t option
(** In this database and collection. *)

val write : Server.t -> string * string -> instead_of:Bson.t -> Bson.t -> unit
(** Takes the place of all that match. A server that is read only writes nothing. *)
