(** The name of a role, which says what a user may do. MongoDB's own are all here, and others can be made with [createRole].

    {[
      let reports = Burrow_server.(user "reports" ~password ~roles:[ Role.read "shop"; Role.make "clusterMonitor" ~db:"admin" ])
    ]} *)

type t = { role : string; db : string }

val read : string -> t
(** Of a database, or with ["*"] of every one. *)

val read_write : string -> t

val root : t
(** Everything. *)

val make : string -> db:string -> t
(** By its name, as [make "clusterMonitor" ~db:"admin"]. *)

val bson : t -> Bson.t
(** [{role: "readWrite", db: "shop"}]. *)

val of_bson : db:string -> Bson.t -> t
(** This, or a name alone, which is one of the database that the user is in.
    @raise Burrow_core.Query.Refused.Refused *)

val shown : t -> string
(** ["readWrite@shop"]. *)
