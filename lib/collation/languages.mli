(** The orders of all languages, by the names that MongoDB has for them: [de], [en_US], [de@collation=phonebook], [zh_Hant]. *)

val collation : Bson.t -> Query.Collation.t option
(** From a collation document, with what is usual in its language where it says nothing, see {!Settings.of_bson}. An order is made when
    it is first asked for, and once. *)

val install : unit -> unit
(** From now on {!Query.Collation.of_bson} knows them. [Burrow_system.install] does this. *)

val names : unit -> string list
