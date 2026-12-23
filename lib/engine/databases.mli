(** A directory of databases, one engine to each.

    {[
      let dbs = Databases.at ~sw "/var/lib/app" in
      let main = Databases.get dbs "main" in
      ...
    ]}

    A database is one engine however often it is asked for and through however many handles: within a process its file must be
    open once. *)

type t

exception Invalid_name of string

val at : sw:Eio.Switch.t -> ?durability:Store.durability -> string -> t
(** The databases under this directory. Nothing is read or created yet. Engines opened through it live as long as [sw]. *)

val valid_name : string -> bool
(** What MongoDB accepts: 1 to 63 bytes, without slashes, dots, quotes, spaces and some other signs. So a name never leaves the
    directory. *)

val get : t -> string -> Engine.t
(** Opens the database, creating it if it is new.
    @raise Invalid_name
    @raise Query.Refused.Refused (13297) if there is one whose name differs only in upper and lower case, and (38) if its files are
    damaged, not to be read, or of another version of Burrow *)

val find : t -> string -> Engine.t option
(** The database if it exists. Creates nothing.
    @raise Query.Refused.Refused (38) as {!get} does *)

val opened : t -> (string * Engine.t) list
(** Those that were asked for already, by their names. *)

val all : t -> (string * Engine.t) list
(** Those that can be opened: one that cannot is no hindrance for the others. *)

val names : t -> string list

val remove : t -> string -> bool
(** Deletes a database without collections, as {!Engine.destroy} does. The engine is closed then, and {!get} makes a new one. *)
