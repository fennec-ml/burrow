(** Where a database is, in one string.

    - [:memory:] keeps it in memory, and it is gone with the process.
    - [burrow:///var/lib/app/main] keeps it on disk in this process. The last part of the path is the name of the database, and has no dots and spaces, as in
      MongoDB.
    - [burrow://user:password@127.0.0.1:27017/var/lib/app/main] does the same and lets mongosh and drivers in on that port. A host of a single word needs
      one, but for [localhost]: in [burrow://var/lib/app/main] a slash is missing.
    - [mongodb://…] and [mongodb+srv://…] are a MongoDB server.

    Options of a [burrow://] address: [sync=full], [sync=relaxed] or [sync=none] says what a write waits for, see
    {!durability}, and [nosync] is short for [sync=none]. For the endpoint, [readonly] refuses writes from there,
    [tls&cert=…&key=…] encrypts it, and with [replicaset=main] clients see a replica set of this name: many libraries use
    transactions and change streams only with one.

    A [mongodb://] address has the options of MongoDB's drivers. One that they do not have is a mistake, such as [tsl=true]: what is
    meant would silently not be so.

    What stands for itself in an address is written with [%], as in every URL: a password [p@ss] is [p%40ss].

    {[
      Url.parse "burrow:///var/lib/app/main?sync=relaxed"
      = Ok (Burrow { dir = "/var/lib/app"; db = "main"; endpoint = None; durability = Relaxed })
    ]} *)

(** What a write that has returned is safe from. The end of its process is always one of these things, be it killed: then the
    system has all of it. They differ in what a power failure or a crash of the system can do, and in what a write costs. *)
type durability =
  | Full
      (** Nothing is lost: a write returns when the disk has it. That takes some milliseconds, which are shared by all who wait at
          a time. The default. *)
  | Relaxed
      (** Writes return at once, and are brought to the disk ten times a second. A power failure undoes those of the last tenth of
          a second, or a little more if there is much to write; the database is then as it was before the first of them, and
          whole. This is what a [mongod] by itself promises. *)
  | No_sync
      (** Writes return at once, and the system brings them to the disk when it likes, in any order. After a power failure the
          file may be broken. For what can be made again. *)

type endpoint = {
  host : string;
  port : int;  (** 27017 if the address has none *)
  login : (string * string) option;  (** user and password *)
  tls : (string * string) option;  (** files with the certificate and its key *)
  read_only : bool;
  replica_set : string option;  (** the name of the one that clients are to see *)
}

type t =
  | Memory
  | Burrow of { dir : string; db : string; endpoint : endpoint option; durability : durability }
  | Mongo of { uri : string; db : string }  (** [db] is [test] if the address names none, as in every MongoDB client *)

val parse : string -> (t, string) result
(** An address with a mistake is an error that says what is wrong, never a guess. *)

val default_port : int
val default_db : string
