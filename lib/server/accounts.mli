(** Who can log in: the users that the program has named, and those that clients have made with [createUser]. These are kept in
    [admin.system.users] and [admin.system.roles] as MongoDB keeps them, so that a dump of one can be restored into the other. *)

open Burrow

type t

val make : Databases.t -> given:(Account.t * Role.t list) list -> required:bool -> t
(** @param required everybody has to log in, also if there is no user yet. With users that are [given] it is so anyway *)

val required : t -> bool

val find : t -> db:string -> string -> Account.t option
(** By the database that a client gives as its [authSource]. One that was given is found with any where no other has this name. *)

val exist : t -> bool
(** Whether there has been one since the start. *)

val for_the_first : Privilege.rights
(** What whoever comes from this machine may do while there is none: make one, and set up the replica set. *)

val is_given : t -> db:string -> string -> bool

val given_documents : t -> Bson.t list
(** As they would stand among the {!users}. *)

(** {1 As documents} *)

val home : string
(** The database [admin]. *)

val users : string
val roles : string

val version : string * string
(** The database and the collection that say in which version of MongoDB's form the others are. *)

val id : db:string -> string -> string
val all : t -> string -> Bson.t list
val user : t -> db:string -> string -> Bson.t option
val role : t -> Role.t -> Bson.t option

val changed : t -> db:string -> string -> unit
(** The document of this user is not as it was, or not there any more. *)

val all_changed : t -> unit
(** So are those of roles, or of many users. *)

(** {1 Roles} *)

val there_is : t -> Role.t -> bool

val roles_of : Bson.t -> Role.t list
(** Those that the document of a user or of a role names. *)

val made_roles : t -> Role.t list
(** Those that are not built in. *)

val inherited : t -> Role.t list -> Role.t list
(** These, and all that they bring with them. *)

val own_privileges : t -> Role.t -> Privilege.t list
val privileges : t -> Role.t list -> Privilege.t list
