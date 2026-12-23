(** What a client asks of the {!Program} around the server. *)

val shutdown_fields : (string * Fields.kind) list

val shutdown : Ask.t -> Answer.t
(** Never answers. *)

val rotate : Ask.t -> Answer.t
val command_line : Ask.t -> Answer.t
val log_fields : (string * Fields.kind) list
val log : Ask.t -> Answer.t
