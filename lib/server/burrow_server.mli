(** Lets mongosh, Compass and MongoDB drivers in, over MongoDB's own protocol.

    {[
      let dbs = Burrow.Databases.at ~sw "/var/lib/app" in
      Burrow_server.serve ~sw ~net ~users:[ Burrow_server.user "ops" ~password ] dbs
    ]}

    {v mongosh mongodb://ops:…@localhost:27017/main v}

    What a client writes goes through the same engine as what the program writes, so live queries see it. *)

module Role = Role

type user

val user : ?roles:Role.t list -> string -> password:string -> user
(** Without [roles] it may do everything. *)

(** Who logged in, who failed to, and what was refused. *)
module Audit = Wire_server.Audit

val serve :
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  ?addr:Eio.Net.Sockaddr.stream ->
  ?users:user list ->
  ?read_only:bool ->
  ?tls:Tls.Config.server ->
  ?max_message_bytes:int ->
  ?max_connections:int ->
  ?audit:(Audit.event -> unit) ->
  ?slow_ms:int ->
  Burrow.Databases.t ->
  unit
(** Listens until [sw] ends, and returns at once. By default on port 27017 for this machine alone.

    With [users] a client has to log in (SCRAM-SHA-256); without, whoever reaches the port may do everything. A client can never
    run code: there is no [$where]. [slow_ms] logs each command that took at least so long.
    @raise Eio.Io if the address is taken *)

val serve_endpoint :
  sw:Eio.Switch.t -> net:_ Eio.Net.t -> ?audit:(Audit.event -> unit) -> Burrow_core.Url.endpoint -> Burrow.Databases.t -> unit
(** {!serve}, as a [burrow://user:password@host:port/…] address says. *)

(** {1 Other databases} *)

module Client = Wire_client
module Replication = Replication

(** BSON as bytes, as the protocol carries it. *)
module Bson_wire = Bson_wire
