(** Commands about sessions, which drivers begin without asking and end when they close. *)

val start : Ask.t -> Answer.t

val id_fields : Fields.t
(** Of each session in a list. *)

val end_ : Ask.t -> Answer.t
val refresh : Ask.t -> Answer.t
val kill : Ask.t -> Answer.t

val commit : Ask.t -> Answer.t
(** Can be asked again and again. *)

val committed : Ask.t -> string list
(** The databases that have to be on the disk, so that what was committed last in this session is. *)

val abort : Ask.t -> Answer.t

(** {1 Those of others} *)

val user_fields : Fields.t
val kill_users : Ask.t -> Answer.t
val pattern_fields : Fields.t
val kill_patterns : Ask.t -> Answer.t

val owner : Bson.t -> string
(** Of a user as it is named, [{user: "ann", db: "shop"}]: see {!Session.owner}. *)

val listed : Ask.t -> all:bool -> users:Bson.t list -> Bson.t list
(** For [$listLocalSessions]: the sessions of who asks, or [all], or those of these users. *)

val uuid : unit -> string
(** A random one, of 16 bytes. *)
