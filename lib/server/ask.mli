(** A command that is being answered, and what all of them need to know. *)

open Burrow

type retry = { number : int64; perhaps : bool  (** it may have been done before *) }
(** What a driver sends with a write, so that it can send it again if it hears nothing of it. *)

type functions = { mutable shared : (Engine.t option * Query.Script.shared) list }
(** What the functions in JavaScript of all statements share. The conditions of each database do so by themselves, since they know what lies in its
    [system.js]. *)

type t = {
  server : Server.t;
  peer : Peer.t;
  running : Running.t;
  db : string;
  name : string;  (** as the client wrote it, which is the name of its first field *)
  cmd : Bson.t;
  documents : string list;  (** those of an [insert] that came beside it, encoded; see {!Frame.message} *)
  size : int;  (** the bytes that the message had *)
  session : string option;  (** see {!Session.key} *)
  transaction : Transaction.t option;  (** that it is a statement of *)
  snapshot : Snapshots.state option;  (** what to read from outside of one *)
  retry : retry option;
  seen : Seen.t;
  functions : functions;
}

val pace : t -> unit -> unit
(** For everything in the engine that may take long. *)

val host : t -> Query.Aggregate.host
(** For a pipeline that nothing but the documents that it is given has to do with. *)

val effort : t -> Effort.t
(** Likewise, to be told what was read. *)

val tx : t -> Engine.session option
(** Where to read, if it is a snapshot. In a transaction the {!engine} itself is another one. *)

val within : t -> Snapshots.state option -> (t -> 'a) -> 'a
(** Reads from this snapshot, if it is one. *)

val as_of : t -> (string * Bson.t) list
(** What tells the client the time of the snapshot, if it reads from one. *)

val done_before : t -> Engine.t -> Retries.what option
(** What this write did in that database when it came for the first time. *)

(** {1 Where} *)

val namespace : t -> string -> string

val collection_name : t -> Bson.t option -> string
(** @raise Query.Refused.Refused (73) if it is none that a collection can have *)

val is_log : t -> string -> bool
(** Whether it is [local.oplog.rs], which there is as soon as a replica set has begun; see {!Derived}. *)

val to_write : t -> string -> string
(** For a collection that is written to.
    @raise Query.Refused.Refused (73) for the names that MongoDB keeps for itself, and those with a [$] *)

val engine : t -> Engine.t
(** Of the database, which is made if it is not there, or a transaction's own of it. *)

val engine_opt : t -> Engine.t option

val with_uuid : t -> string -> string option
(** The collection of the database that has these 16 bytes. *)

val collection : t -> string
(** The one that the command names first, as in [{find: "people"}]. *)

val existing : t -> string -> (Engine.t * Engine.collection) option

val there : t -> string -> Engine.t * Engine.collection
(** @raise Query.Refused.Refused (26) if there is no such collection *)

val no_view : t -> Engine.collection -> unit
(** @raise Query.Refused.Refused (166) if it is one *)

(** {1 Options that several commands have} *)

val is_raw : t -> Engine.collection -> bool
(** Whether this is a time series, and the client asks with [rawData] for its buckets instead of the measurements. *)

val refuse_option : string -> 'a
(** 72: one that would change the answer, and that Burrow does not have. *)

val scope : string
(** The field of a command that has variables for its functions in JavaScript, if it was made of another one: no client can send it. *)

val vars : t -> ?tx:Engine.session -> ?of_:Engine.t * Engine.collection -> Bson.t -> Query.Vars.t
(** What the command or one of its statements is read with: its [collation], and what [let] says in the command.
    @param tx where to read, if it is not where all of the command does
    @param of_ the collection, which can have a collation for all that says none *)

val end_functions : functions -> unit
(** Gives their memory back. Those of a cursor begin anew with the next batch, as with MongoDB. *)
