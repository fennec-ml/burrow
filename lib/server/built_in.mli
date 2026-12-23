(** The roles that are there from the start, as MongoDB has them: [read], [readWrite], [dbAdmin], [dbOwner] and [userAdmin] in
    each database, and in [admin] those for all databases and for the server.

    They are written down with the actions that something in Burrow asks for. *)

val privileges : Role.t -> Privilege.t list option
(** [None] if it is not one of them. *)

val is : Role.t -> bool

val all : db:string -> Role.t list
(** Those of a database. *)
