(** The orders of all languages, by the names that MongoDB has for them: [de], [en_US], [de@collation=phonebook], [zh_Hant]. *)

val collation : of_collection:bool -> Bson.t -> Query.Collation.t option
(** From a collation document, with what is usual in its language where it says nothing, see {!Settings.of_bson}, or that of a collection,
    see {!Settings.completed}. An order is made when it is first asked for, and once. *)

val install : unit -> unit
(** From now on {!Burrow_core.Query.Collation} knows them. [Burrow_system.install] does this. *)

val names : unit -> string list
