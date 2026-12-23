(** What a server says about itself. *)

val version : string
val wire_version : int
(** The newest of MongoDB's protocol that is spoken here. *)

val largest_document : int
val largest_batch : int
val host : Ask.t -> string
val about : Ask.t -> Bson.t

(** {1 Commands} *)

val build_info : Ask.t -> Answer.t
val server_status : Ask.t -> Answer.t
val host_info : Ask.t -> Answer.t
val connection_status : Ask.t -> Answer.t
val get_parameter : Ask.t -> Answer.t
val set_parameter : Ask.t -> Answer.t
val command_line : Ask.t -> Answer.t

val fail_point : Ask.t -> Answer.t
(** See {!Failing}. *)

val log : Ask.t -> Answer.t
val profile_fields : (string * Fields.kind) list
val profile : Ask.t -> Answer.t
val default_concerns : Ask.t -> Answer.t
