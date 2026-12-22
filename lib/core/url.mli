(** Where a database is, in one string.

    - [:memory:] keeps it in memory, and it is gone with the process.
    - [burrow:///var/lib/app/main] keeps it on disk in this process. The last part of the path is the name of the database.
    - [burrow://user:password@127.0.0.1:27017/var/lib/app/main] does the same and lets mongosh and drivers in on that port.
    - [mongodb://…] and [mongodb+srv://…] are a MongoDB server.

    Options of a [burrow://] address: [readonly] refuses writes from the endpoint, [tls&cert=…&key=…] encrypts it, and
    [nosync] does not wait for the disk. Without that wait a killed process still loses nothing, but a power cut may damage the
    database, so it is for one that can be thrown away.

    What stands for itself in an address is written with [%], as in every URL: a password [p@ss] is [p%40ss].

    {[
      Url.parse "burrow:///var/lib/app/main"
      = Ok (Burrow { dir = "/var/lib/app"; db = "main"; endpoint = None; sync = true })
    ]} *)

type endpoint = {
  host : string;
  port : int;  (** 27017 if the address has none *)
  login : (string * string) option;  (** user and password *)
  tls : (string * string) option;  (** files with the certificate and its key *)
  read_only : bool;
}

type t =
  | Memory
  | Burrow of { dir : string; db : string; endpoint : endpoint option; sync : bool }
  | Mongo of { uri : string; db : string }  (** [db] is [test] if the address names none, as in every MongoDB client *)

val parse : string -> (t, string) result
(** An address with a mistake is an error that says what is wrong, never a guess. *)

val default_port : int
val default_db : string
