(** Collections and databases as a whole. *)

val create_fields : (string * Fields.kind) list
val create : Ask.t -> Answer.t
val change_fields : (string * Fields.kind) list

val change : Ask.t -> Answer.t
(** [collMod] *)

val drop : Ask.t -> Answer.t
val drop_database_fields : (string * Fields.kind) list
val drop_database : Ask.t -> Answer.t
val rename_fields : (string * Fields.kind) list
val rename : Ask.t -> Answer.t

val split : string -> string -> string * string
(** ["shop.orders"] into its database and its collection. The first says what it is, if it is refused. *)

val renamed : Ask.t -> string * string
(** The database and the collection that a rename is about. *)

val renamed_to : Ask.t -> string * string

val list_fields : (string * Fields.kind) list
val list : Ask.t -> Answer.t
val databases_fields : (string * Fields.kind) list
val databases : Ask.t -> Answer.t

val selected : Ask.t -> Bson.t list -> Bson.t list
(** Those that the [filter] of the command matches. *)
