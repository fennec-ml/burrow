(** Somebody who can log in. A connection that has done so keeps the account, so that whatever changes about it has effect with
    the next command. *)

type t = private {
  name : string;
  db : string;  (** the database that it belongs to, which says nothing about what it may do *)
  mutable credentials : Scram.credential list;
  mutable roles : Role.t list;
  mutable inherited : Role.t list;  (** these, and those that they bring with them *)
  mutable privileges : Privilege.t list;
  mutable rights : Privilege.rights;
  mutable there : bool;  (** or it was dropped *)
}

val make : string -> db:string -> t
(** Without a password or a role. *)

val can_log_in : t -> Scram.credential list -> unit
val may : t -> Role.t list -> inherited:Role.t list -> Privilege.t list -> unit
val is_gone : t -> unit

val shown : db:string -> string -> string
(** ["ada@admin"]. *)

val bson : t -> Bson.t
(** [{user: "ada", db: "admin"}]. *)

(** {1 Credentials} *)

val with_password :
  ?mechanisms:Scram.mechanism list -> ?digested:bool -> ?pace:(unit -> unit) -> rounds:(Scram.mechanism -> int) -> user:string -> string -> Scram.credential list
(** @param digested the password is the {!Scram.old_password} already
    @param pace see {!Scram.credential} *)

val credentials_bson : Scram.credential list -> Bson.t
(** As they stand in [admin.system.users], here and in MongoDB. *)

val credentials_of_bson : Bson.t -> Scram.credential list
