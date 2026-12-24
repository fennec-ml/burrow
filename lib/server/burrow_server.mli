(** Lets mongosh, Compass and MongoDB drivers in, over MongoDB's own protocol.

    For one user an address says it all, as [burrow://ops:secret@127.0.0.1:27017/var/lib/app/main] does to {!Burrow_db.connect}, see {!Burrow_core.Url}. For
    more than that a program opens the directory with its databases, and uses them itself as well. This one links [burrow.db], [burrow.server] and [eio_main]:

    {[
      open Burrow_core

      let users =
        Burrow_server.
          [ user "ops" ~password:(Sys.getenv "OPS_PASSWORD");
            user "reports" ~password:(Sys.getenv "REPORTS_PASSWORD") ~roles:[ Role.read "main" ] ]

      let () =
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        let dbs = Burrow.Databases.at ~sw "/var/lib/app" in
        Burrow_server.serve ~sw ~net:(Eio.Stdenv.net env) ~users dbs;
        (* the same as burrow:///var/lib/app/main *)
        let db = Burrow_db.embedded (Burrow.Databases.get dbs "main") in
        ignore (Burrow_db.insert (Burrow_db.collection db "orders") (Bson.doc [ ("paid", Bson.bool false) ]));
        Eio.Fiber.await_cancel ()
    ]}

    {v mongosh mongodb://ops@localhost:27017/main v}

    What a client writes goes through the same engine as what the program writes, so live queries see it. To a client this is a
    MongoDB 8 that is alone, and has transactions and change streams all the same. Some libraries want to see a {!type-replica_set}
    before they use them. {{!page-server}The page about the server} says what is different from a [mongod]. *)

module Role = Role
module Event = Event
module Failing = Failing

type user

val user : ?roles:Role.t list -> string -> password:string -> user
(** Without [roles] it may do everything. Raises [Invalid_argument] for a password that no client could log in with, because SASLprep would
    change it. *)

type replica_set

val replica_set : ?host:string -> ?begun:bool -> string -> replica_set
(** Clients see the only member of a replica set with this name.
    @param host the [host:port] that they are told to connect to. Without it, it is the address that each has reached
    @param begun is false if someone is still to begin it with [rs.initiate()], as programs do that start a mongod: then it
    answers as one that is not begun when it is asked about itself, but writes all the same. What it is told then stays *)

val serve :
  sw:Eio.Switch.t ->
  net:_ Eio.Net.t ->
  ?addr:Eio.Net.Sockaddr.stream ->
  ?users:user list ->
  ?read_only:bool ->
  ?replica_set:replica_set ->
  ?log:Burrow.Oplog.reach ->
  ?tls:Tls.Config.server ->
  ?max_message_bytes:int ->
  ?max_connections:int ->
  ?max_command_memory:int ->
  ?test_commands:bool ->
  ?on_event:(Event.t -> unit) ->
  ?slow_ms:int ->
  Burrow.Databases.t ->
  unit
(** Listens until [sw] ends, and returns at once. By default on port 27017 for this machine alone. Raises [Unix.Unix_error] if the
    address is taken.

    With [users] a client has to log in; without, whoever reaches the port may do everything. One that may can make others with
    [createUser], which stay.
    @param addr another port is [`Tcp (Eio.Net.Ipaddr.V4.loopback, 27018)], and [`Tcp (Eio.Net.Ipaddr.V4.any, 27017)] is for clients on other machines.
    They need [users] and [tls] then
    @param tls encrypts every connection, see {!val-tls}. Clients have to connect by a host name: some drivers send an address as the name they
    expect, which is not allowed in TLS and refused, and so is a name with an underscore.
    @param replica_set for libraries that want one before they use transactions and change streams
    @param log how far back a change stream can begin. The databases keep a log then, as they do for a [replica_set], with {!Burrow.Oplog.usual} if nothing
    is said
    @param max_connections more at a time are turned away: 10 000 if it is not given, and never more than four fifths of the files that this process may have
    open (see [ulimit -n]), for its databases need some as well
    @param max_command_memory the bytes that one command may make this process grow by, as a group with millions of keys does, before it is
    refused with MongoDB's number for that (146). If it is not given that is 1 GB, or half of the memory that the process may have if that is less
    @param test_commands clients can make commands fail with [configureFailPoint], as with [enableTestCommands] of a mongod: to
    see how a program bears it, see {!Failing}. Nothing for an endpoint that others use
    @param on_event hears of connections, logins, refusals, and commands that took [slow_ms] or longer *)

val tls : cert:string -> key:string -> Tls.Config.server
(** From two files in PEM, as [openssl] and Let's Encrypt make them: the certificate, with those that vouch for it behind it, and its private key.
    Raises [Sys_error] or [Failure], which say what is wrong with them. They are read now, and not again when there are new ones.
    {[
      let tls = Burrow_server.tls ~cert:"/etc/app/fullchain.pem" ~key:"/etc/app/privkey.pem" in
      Burrow_server.serve ~sw ~net ~addr:(`Tcp (Eio.Net.Ipaddr.V4.any, 27017)) ~users ~tls dbs
    ]} *)

val serve_endpoint :
  sw:Eio.Switch.t -> net:_ Eio.Net.t -> ?on_event:(Event.t -> unit) -> ?slow_ms:int -> Burrow_core.Url.endpoint -> Burrow.Databases.t -> unit
(** {!serve}, as a [burrow://user:password@host:port/…] address says. *)

val version : string
(** The MongoDB that it takes itself for, for drivers do what they know this one can do. *)

val error_name : int -> string
(** What MongoDB calls one of its numbers, as [codeName] says: ["DuplicateKey"] for 11000. *)

val misfit : ?collation:Query.Collation.t -> rule:Bson.t -> Bson.t -> Bson.t
(** What it says of a document that a validator does not take, as the [errInfo] of a refusal with 121: which parts of the rule are not met, and why. *)

(** {1 Step by step}

    For a server that is a program of its own, listens on several addresses, or ends before the program does. The program
    [burrow] is made of this. *)

module Program = Program

type profiling

val profiling : ?sample_rate:float -> ?filter:Bson.t -> [ `Nothing | `Slow | `All ] -> profiling
(** What goes into the [system.profile] of each database, until somebody says something else with the command [profile].
    @param sample_rate how many of the slow ones are recorded and told as {!Event.Slow}, from 0 to 1
    @param filter those that match are, and not those that are slow
    @raise Burrow_core.Query.Refused.Refused for a filter that is none *)

type t

val make :
  sw:Eio.Switch.t ->
  ?users:user list ->
  ?login_needed:bool ->
  ?read_only:bool ->
  ?replica_set:replica_set ->
  ?log:Burrow.Oplog.reach ->
  ?max_message_bytes:int ->
  ?max_connections:int ->
  ?max_command_memory:int ->
  ?test_commands:bool ->
  ?on_event:(Event.t -> unit) ->
  ?slow_ms:int ->
  ?profiling:profiling ->
  ?program:Program.t ->
  Burrow.Databases.t ->
  t
(** Nobody can reach it yet.
    @param login_needed everybody has to log in, also if there are no [users]: then whoever comes from this machine can make
    the first one, and nothing else *)

val set_parameter : t -> string -> string -> bool
(** What [mongod --setParameter name=value] does; [false] if there is no parameter with this name.
    @raise Burrow_core.Query.Refused.Refused for a value that it cannot have *)

val configuration : t -> Bson.t option
(** Of its replica set, if that was begun, maybe in an earlier life: what [rs.conf()] shows. *)

val listen : t -> net:_ Eio.Net.t -> ?tls:Tls.Config.server -> ?plain_too:bool -> Eio.Net.Sockaddr.stream -> Eio.Net.Sockaddr.stream
(** From now on clients can come. Returns the address with the port, if that was 0 and the system chose one.
    Raises [Unix.Unix_error] with the address if that is taken, or not one of this machine.
    @param plain_too with [tls]: also those who do not encrypt are let in *)

val addresses : _ Eio.Net.t -> string -> port:int -> Eio.Net.Sockaddr.stream list
(** Of a name or an address of this machine; none if nobody knows it. *)

val shown : Eio.Net.Sockaddr.stream -> string
(** ["127.0.0.1:27017"], ["[::1]:27017"], or the path of a socket. *)

val finish : t -> unit
(** Lets nobody in any more, ends what is being done, and returns when all clients have their answers, or after some seconds.
    The connections end with the switch. *)

(** {1 Other databases} *)

module Client = Client
module Replication = Replication
