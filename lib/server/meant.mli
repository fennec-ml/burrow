(** [collectionUUID]: which collection a client means, whatever has its name by now.

    Between two commands of a client somebody else may have dropped a collection and made another of the same name, or renamed it.
    Whoever sends the UUID along, which [listCollections] tells, is refused then, and learns the name that it has now.

    {[
      insert people {collectionUUID: UUID("...")}: 361, {expectedCollection: "people", actualCollection: "people_of_2026"}
    ]} *)

val name : string
val field : string * Fields.kind

val check : Ask.t -> string -> Bson.t -> unit
(** That the collection of this name is the one that is meant, if the command or the part of it says which.
    @raise Answer.Failed (361) if it is another one, or not there *)

val first : (Ask.t -> Answer.t) -> Ask.t -> Answer.t
(** That of a command which begins with the name of its collection, and then the command. *)
