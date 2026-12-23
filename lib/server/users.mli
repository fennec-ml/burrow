(** Who may log in, as far as a client may know. *)

val info_fields : (string * Fields.kind) list

val info : Ask.t -> Answer.t
(** [usersInfo]. Who may not write in [admin] is told of himself only. *)

val roles_fields : (string * Fields.kind) list
val roles : Ask.t -> Answer.t
