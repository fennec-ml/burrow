(** The entries of an index, and the bytes they are looked up by. *)

val longest : int
(** The bytes of an encoded key that an index keeps; {!shorten} makes a longer one fit. *)

val id : Bson.t -> string
(** The key of a document in the table of its collection.
    @raise Query.Refused.Refused for an array or a regular expression *)

val longest_id : int
val hash : int
(** The last bytes of what was cut. *)

val id_is_cut : string -> bool

val shorten : string -> string
(** Itself, if it is no longer than {!longest}. *)

val successor : string -> string option
(** The first string after all that begin with this one. *)

val key : Query.Key.spec -> Bson.t list -> string
(** One entry of a document, with a value for each field; as {!entries} has it. *)

type entries = { keys : string list;  (** sorted; to be followed by the id *) arrays : int list;  (** {!Query.Key.arrays} *) cut : bool }

val entries : Catalog.index -> Bson.t -> entries
val untouched : Catalog.index -> Bson.t -> Bson.t -> bool
(** Whether an update left alone all that the index looks at. Says no when in doubt. *)
