(** What a replica set knows of itself: the document that [rs.initiate()] is given and that [rs.conf()] shows.

    {[
      let c = Configuration.read ~name:"rs0" (Bson.doc [ ("_id", String "rs0"); ("members", Array members) ]) in
      Configuration.host c (* Some "db.example.com:27017" *)
    ]}

    A set of Burrow has one member, so nearly all of it is only kept for whom asks for it again. *)

type t

val usual : ?host:string -> string -> t
(** For a set of this name.
    @param host what clients are told to connect to. If it is not said, each is told the address that it came by *)

val read : name:string -> ?was:t -> ?force:bool -> Bson.t -> t
(** What someone wants it to be. Any host is taken: only the clients can tell whether it leads here.
    @param was the one that it takes the place of, which has to have a lower version unless it is forced
    @raise Query.Refused.Refused (93 and 103) also for more than one member *)

val kept : name:string -> Bson.t -> t option
(** One that was written down, if it is of the set with this name. *)

val document : t -> Bson.t
(** As it is written down. Its member has no host if none was said. *)

val shown : t -> reached:string -> Bson.t
(** With the host that a client is told that came by this address. *)

val host : t -> reached:string -> string
val version : t -> int
