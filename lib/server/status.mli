(** What a server says about itself. *)

val version : string
val compatibility : string
val wire_version : int
(** The newest of MongoDB's protocol that is spoken here. *)

val largest_document : int
val largest_batch : int
val started : float

val host : Ask.t -> string
(** The name of this machine, and the port that was reached. *)

val about : Ask.t -> Bson.t

(** {1 Commands} *)

val build_info : Ask.t -> Answer.t
val server_status : Ask.t -> Answer.t

val top : Ask.t -> Answer.t
(** See {!Top}. *)

val set_compatibility : Ask.t -> Answer.t
val host_info : Ask.t -> Answer.t
val connection_status : Ask.t -> Answer.t

val fail_point : Ask.t -> Answer.t
(** See {!Failing}. *)

val profile_fields : (string * Fields.kind) list
val profile : Ask.t -> Answer.t
