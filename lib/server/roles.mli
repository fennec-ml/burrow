(** The commands about roles: [createRole], [grantPrivilegesToRole], [rolesInfo] and the others. *)

val create_fields : (string * Fields.kind) list
val create : Ask.t -> Answer.t
val update_fields : (string * Fields.kind) list
val update : Ask.t -> Answer.t
val grant_roles : Ask.t -> Answer.t
val revoke_roles : Ask.t -> Answer.t
val grant_privileges : Ask.t -> Answer.t
val revoke_privileges : Ask.t -> Answer.t
val drop : Ask.t -> Answer.t
val drop_all : Ask.t -> Answer.t
val info_fields : (string * Fields.kind) list
val info : Ask.t -> Answer.t

val asked_for : Ask.t -> Role.t list option
(** By [rolesInfo], which without names is about all of the database. *)
