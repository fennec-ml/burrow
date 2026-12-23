(** Commands about sessions, which drivers begin without asking and end when they close. *)

val start : Ask.t -> Answer.t

val id_fields : Fields.t
(** Of each session in a list. *)

val end_ : Ask.t -> Answer.t
val refresh : Ask.t -> Answer.t
val kill : Ask.t -> Answer.t

val commit : Ask.t -> Answer.t
(** Can be asked again and again. *)

val abort : Ask.t -> Answer.t

(** {1 Those of others} *)

val user_fields : Fields.t
val kill_users : Ask.t -> Answer.t
val pattern_fields : Fields.t
val kill_patterns : Ask.t -> Answer.t

val listed : Ask.t -> all:bool -> Bson.t list
(** For [$listLocalSessions].
    @param all those of others too *)

val uuid : unit -> string
(** A random one, of 16 bytes. *)
