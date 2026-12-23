(** The orders of all languages, by the names that MongoDB has for them: [de], [en_US], [de@collation=phonebook], [zh_Hant]. *)

val find : string -> (Query.Collation.language, string option) result
(** Or the name that may have been meant: [de] for [de_DE]. An order is made when it is first asked for, and once. *)

val install : unit -> unit
(** From now on {!Query.Collation.of_bson} knows them. [Burrow_system.install] does this. *)

val names : unit -> string list
