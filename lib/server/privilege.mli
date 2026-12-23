(** What a role allows: actions on a resource, as MongoDB names them.

    {[
      let rights = Privilege.(rights [ on "shop" "orders" [ "find"; "insert" ] ]) in
      Privilege.on_collection rights ~db:"shop" ~name:"orders" "find"
    ]} *)

type resource =
  | Cluster  (** the server itself *)
  | Everything
  | Collections of { db : string; name : string }
      (** where [""] is every one: all databases but [local] and [config], and all collections whose names do not begin with
          [system.], which have to be named *)

type t = { resource : resource; actions : string list }

val on : string -> string -> string list -> t
val on_cluster : string list -> t

val bson : t -> Bson.t
(** [{resource: {db: "shop", collection: "orders"}, actions: ["find"]}]. *)

val of_bson : Bson.t -> t
(** @raise Query.Refused.Refused (2) for a resource or an action that there is not *)

val merge : t list -> t list
(** One for each resource. *)

val without : t list -> t list -> t list

(** {1 Asking} *)

type rights
(** Many of them, to be asked with each command. *)

val rights : t list -> rights
val on_the_cluster : rights -> string -> bool

val on_database : rights -> db:string -> string -> bool
(** Of what is done to a database as a whole, like dropping it or making a user in it. *)

val on_collection : rights -> db:string -> name:string -> string -> bool

val something_on : rights -> db:string -> name:string -> bool
(** Whether anything is allowed on that collection. *)

val somewhere_in : rights -> db:string -> bool
(** Or anywhere in that database. *)
