(** A directory of databases, one engine to each.

    {[
      let dbs = Databases.at ~sw "/var/lib/app" in
      Engine.collection_names (Databases.get dbs "main")
    ]}

    A database is one engine however often it is asked for and through however many handles: within a process its file must be
    open once. *)

type t

exception Invalid_name of string

val rule : string
(** What such a name breaks, in words. *)

val at : sw:Eio.Switch.t -> ?durability:Store.durability -> string -> t
(** The databases under this directory. Nothing is read or created yet. Engines opened through it live as long as [sw]. *)

val valid_name : string -> bool
(** What MongoDB accepts: 1 to 63 bytes of UTF-8, without slashes, dots, double quotes, spaces and dollar signs. So a name never leaves
    the directory. *)

val get : t -> string -> Engine.t
(** Opens the database, creating it if it is new.
    @raise Invalid_name
    @raise Query.Refused.Refused (13297) if there is one whose name differs only in upper and lower case, or in what the disk does not tell
    apart, (38) if its files are damaged, not to be opened or made, or of another version of Burrow, and (264) if this process has as many files open as
    it may *)

val find : t -> string -> Engine.t option
(** The database if it exists. Creates nothing.
    @raise Query.Refused.Refused (38) and (264) as {!get} does *)

val look_into : t -> string -> unit
(** Opens a database that nobody has asked for, only to see that this can be done. If something in it happens by itself, see {!Engine.is_at_work}, it stays
    open and does so from now on.
    @raise Query.Refused.Refused (38) and (264) as {!get} does *)

val all : t -> (string * Engine.t) list
(** Those that can be opened: one that cannot is no hindrance for the others.
    @raise Query.Refused.Refused (264) if there is no room for all of them among the open files of this process, for some would not be all *)

val opened : t -> (string * Engine.t) list
(** Those that were asked for already, by their names. *)

val whenever_opened : t -> (Engine.t -> unit) -> unit -> unit
(** Calls this with each database that is opened from now on and stays open, before anybody else has it. What comes back ends that. *)

val names : t -> string list

val remove : t -> string -> bool
(** Deletes a database without collections, as {!Engine.destroy} does. The engine is closed then, and {!get} makes a new one. *)

val keep_logs : t -> ?reach:Oplog.reach -> unit -> unit
(** All keep a log from now on, as with {!Engine.keep_log}, and those that are made later keep one from their beginning, by whatever
    process. That is remembered in the log of the database [admin].
    {[
      Databases.keep_logs dbs ~reach:{ Oplog.usual with seconds = 86_400. } ()
    ]}
    @param reach of all of them. If it is not said, one that has a log keeps it as it is, and the others get the {!Oplog.usual} *)

val logs : t -> Oplog.reach option
(** What was said so. *)

val await : t -> seconds:float -> (unit -> 'a option) -> 'a option
(** Looks, and again after each write to any of them, until there is something or so much time has passed; see {!Engine.await}. That
    another process has made a database is noticed within a second. *)

val noticing : t -> (unit -> unit) -> (unit -> 'a) -> 'a
(** Does the second, and calls the first whenever a database has come or gone meanwhile, which is noticed within a second if it was another
    process. *)
