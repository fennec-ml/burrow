(** The commands about users: [createUser], [updateUser], [usersInfo] and the others. What they write is read by {!Accounts}. *)

open Burrow

val create_fields : (string * Fields.kind) list
val create : Ask.t -> Answer.t
val update_fields : (string * Fields.kind) list
val update : Ask.t -> Answer.t
val grant : Ask.t -> Answer.t
val revoke : Ask.t -> Answer.t
val drop : Ask.t -> Answer.t
val drop_all : Ask.t -> Answer.t
val info_fields : (string * Fields.kind) list
val info : Ask.t -> Answer.t

(** {1 What a command says} *)

type asked = Everybody | All_here | These of (string * string) list  (** their names and databases *)

val asked_for : Ask.t -> asked
(** By [usersInfo]. *)

val name_asked : Ask.t -> string
val roles_named : Ask.t -> Role.t list

val some_roles : Ask.t -> Role.t list
(** @raise Query.Refused.Refused if there are none *)

val no_restrictions : Ask.t -> unit
(** From where someone may log in, which Burrow does not have. *)

(** {1 Their documents} *)

val kept : Ask.t -> string -> Engine.t * Engine.collection
(** The {!Accounts.users} or the {!Accounts.roles}, with their index. *)

val by_id : string -> Bson.t

val change : Ask.t -> string -> string -> (Bson.t -> Bson.t) -> bool
(** In one of the two collections the document with this [_id]; [false] if there is none. *)

val with_field : Bson.t -> string -> Bson.t -> Bson.t
val with_roles : Bson.t -> (Role.t list -> Role.t list) -> Bson.t
val added : Role.t list -> Role.t list -> Role.t list
val removed : Role.t list -> Role.t list -> Role.t list
