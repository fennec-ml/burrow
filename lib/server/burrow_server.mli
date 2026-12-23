(** Lets mongosh, Compass and MongoDB drivers in, over MongoDB's own protocol.

    {[
      let dbs = Burrow.Databases.at ~sw "/var/lib/app" in
      Burrow_server.serve ~sw ~net ~users:[ Burrow_server.user "ops" ~password ] dbs
    ]}

    {v mongosh mongodb://ops:…@localhost:27017/main v}

    What a client writes goes through the same engine as what the program writes, so live queries see it. To a client this is a
    MongoDB 7 without replication, which has change streams all the same. Transactions are for the program alone, and there is
    no JavaScript. *)

module Role = Role
module Event = Event
module Failing = Failing

type user

val user : ?roles:Role.t list -> string -> password:string -> user
(** Without [roles] it may do everything. *)

type replica_set

val replica_set : ?host:string -> string -> replica_set
(** Clients see the only member of a replica set with this name.
    @param host the [host:port] that they are told to connect to. Without it, it is the address that each has reached *)

val serve :
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  ?addr:Eio.Net.Sockaddr.stream ->
  ?users:user list ->
  ?read_only:bool ->
  ?replica_set:replica_set ->
  ?tls:Tls.Config.server ->
  ?max_message_bytes:int ->
  ?max_connections:int ->
  ?test_commands:bool ->
  ?on_event:(Event.t -> unit) ->
  ?slow_ms:int ->
  Burrow.Databases.t ->
  unit
(** Listens until [sw] ends, and returns at once. By default on port 27017 for this machine alone.

    With [users] a client has to log in (SCRAM-SHA-256); without, whoever reaches the port may do everything.
    @param tls encrypts every connection. Clients have to connect by a host name: some drivers send an address as the name they
    expect, which is not allowed in TLS and refused, and so is a name with an underscore.
    @param test_commands clients can make commands fail with [configureFailPoint], as with [enableTestCommands] of a mongod: to
    see how a program bears it, see {!Failing}. Nothing for an endpoint that others use
    @param on_event hears of logins, refusals, and commands that took [slow_ms] or longer
    @raise Eio.Io if the address is taken *)

val serve_endpoint :
  sw:Eio.Switch.t -> net:_ Eio.Net.t -> ?on_event:(Event.t -> unit) -> ?slow_ms:int -> Burrow_core.Url.endpoint -> Burrow.Databases.t -> unit
(** {!serve}, as a [burrow://user:password@host:port/…] address says. *)

(** {1 Other databases} *)

module Client = Client
module Replication = Replication
