(** What a collection is made with, all together and in MongoDB's order: as [create] takes it and [listCollections] shows it. *)

val images : string
(** The option with which the log has the documents as they were, too, for change streams that ask for that. *)

val has_images : Bson.t -> bool

val storage : Bson.t -> Bson.t option
(** What was said of the storage engine. It means nothing here, and is given back. *)

val collation : Bson.t -> Query.Collation.t option
(** The one that all operations and new indexes have that name none. *)

val all : ?temporary:bool -> ?collation:Query.Collation.t -> ?storage:Bson.t -> Kind.t -> images:bool -> Validation.t option -> Bson.t
(** @param temporary says that, too *)
