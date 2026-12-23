(** What a collection is made with, all together and in MongoDB's order: as [create] takes it and [listCollections] shows it. *)

val images : string
(** The option with which the log has the documents as they were, too, for change streams that ask for that. *)

val has_images : Bson.t -> bool

val all : ?temporary:bool -> Kind.t -> images:bool -> Validation.t option -> Bson.t
(** @param temporary says that, too *)
