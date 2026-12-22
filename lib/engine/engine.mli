(** A database in a directory.

    {[
      let people = Engine.collection db "people" in
      let _id = Engine.insert db people (Bson.doc [ ("name", Bson.str "ada") ]) in
      Engine.find db people ~sort:(Bson.doc [ ("name", Bson.int 1) ]) (Bson.doc [])
    ]}

    Reading takes no lock and sees the state of one moment, from any domain. Writes go through one fiber, which gives all that
    wait to the disk together: a write that has returned survives a power failure, and hundreds at a time cost little more
    than one. What MongoDB refuses raises {!Query.Refused.Refused}, and a full disk {!Store.Full_disk}; nothing of such a
    write remains.

    Several processes can have one database open. An observer hears only of what its own process writes. *)

type t
type collection = Catalog.collection

val open_ :
  sw:Eio.Switch.t ->
  ?durability:Store.durability ->
  ?map_size:int ->
  ?max_dbs:int ->
  ?query_limit:int ->
  ?oplog_keep:int ->
  string ->
  t
(** Makes the directory if it is not there. A process can open it only once, for which there is {!Databases}.
    @param map_size the most bytes the file can grow to, a terabyte; it takes address space only
    @param max_dbs how many collections and indexes there can be, 4096
    @param query_limit the documents that one query may give or sort; beyond it is refused (292)
    @param oplog_keep the entries of the log to keep, a million; with 0 there is no log, and about half as much is written
    @raise Other_format for a file that another version of Burrow wrote and this one cannot read, and says so *)

exception Other_format of string

val close : t -> unit
(** After what is waiting has been written. The end of [sw] does it as well. Using it afterwards raises {!Closed}. *)

exception Closed

val is_closed : t -> bool

(** {2 Collections} *)

val collection : t -> string -> collection
(** Always the same for a name. It is made with its first document, index or validator. *)

val collection_opt : t -> string -> collection option
val collection_names : t -> string list
val name : collection -> string

val create_collection : t -> collection -> ?validator:Bson.t -> unit -> unit
(** Without a document, for who wants to see it listed. *)

val drop_collection : t -> string -> unit
(** With its indexes and validator. The {!type-collection} can still be used, and is then new. *)

val rename_collection : t -> ?replace:bool -> string -> into:string -> unit
(** With its indexes and validator, which takes a copy of it all. An observer sees the documents go from one and come to the
    other.
    @param replace drops the collection that has the name. Without, that is refused (48) *)

(** {2 Transactions} *)

type session
(** What is written in it is seen by it alone until it is committed. All other writes wait meanwhile. *)

val begin_txn : t -> session
val commit_txn : t -> session -> unit
val abort_txn : t -> session -> unit

val transaction_held_for : t -> float option
(** The seconds since the open one began. *)

(** {2 Documents} *)

type updated = Write.updated = { matched : int; modified : int; upserted : Bson.t option }

val insert : t -> ?tx:session -> collection -> Bson.t -> Bson.t
(** Gives back the [_id], an ObjectId made here if there was none. *)

val insert_many : t -> ?tx:session -> ?ordered:bool -> collection -> Bson.t list -> (Bson.t, exn) result list
(** In one go. If one is refused the others go in all the same, unless they come after it and are [ordered] (yes, if not
    said): then the list ends there. *)

val update :
  t -> ?tx:session -> collection -> multi:bool -> upsert:bool -> ?filters:Bson.t list -> Bson.t -> Bson.t -> updated
(** All documents that match or none.
    @param filters the [arrayFilters] *)

val remove : t -> ?tx:session -> ?multi:bool -> collection -> Bson.t -> int

val find_and_modify :
  t -> ?tx:session -> ?sort:Bson.t -> ?upsert:bool -> ?filters:Bson.t list -> collection -> Bson.t ->
  [ `Remove | `Update of Bson.t ] -> Bson.t option * Bson.t option * updated
(** Changes the first document that matches, and gives it back as it was and as it is. *)

val find : t -> ?tx:session -> ?sort:Bson.t -> ?skip:int -> ?limit:int -> ?fields:Bson.t -> collection -> Bson.t -> Bson.t list

val find_one : t -> ?tx:session -> ?sort:Bson.t -> ?skip:int -> ?fields:Bson.t -> collection -> Bson.t -> Bson.t option
val count : t -> ?tx:session -> collection -> Bson.t -> int
val distinct : t -> ?tx:session -> collection -> string -> Bson.t -> Bson.t list

val aggregate : t -> ?tx:session -> collection -> Bson.t list -> Bson.t list
(** Reads all collections in the state of one moment. [$out] and [$merge] write all or nothing. *)

val explain : t -> ?sort:Bson.t -> ?limit:int -> collection -> Bson.t -> Bson.t
(** Which index a query uses: [stage] is [COLLSCAN], [IXSCAN], [IDHACK] or [OR]. *)

(** {3 In parts}

    For a result that should not be in memory all at once. In between nothing is held, others write, and what comes next is
    as it is then: without what is gone meanwhile. *)

type cursor

val cursor : t -> ?sort:Bson.t -> ?skip:int -> ?limit:int -> ?fields:Bson.t -> collection -> Bson.t -> cursor
val next : cursor -> int -> Bson.t list

val next_encoded : cursor -> docs:int -> bytes:int -> string list
(** For who sends them on: without a projection they go from the disk as they are. *)

val at_end : cursor -> bool
(** That there may be more does not mean that there is. *)

val on_scan : (string -> selector:Bson.t -> unit) ref
(** Told of each query that reads a whole collection to find some of it, for want of an index. For tests; a query with an
    index never looks here. *)

(** {2 Observing} *)

val observe_changes :
  t ->
  collection ->
  Backend.query ->
  added:(string -> Bson.t -> unit) ->
  changed:(string -> Bson.t -> string list -> unit) ->
  removed:(string -> unit) ->
  unit ->
  unit
(** The documents of the query as [added], then what happens to them, until the result is called. A write returns after its
    observers were called, unless one of them waits for something. They may write. *)

val fence : collection -> (unit -> unit) -> unit
(** Calls back when the observers have heard of everything written so far. *)

(** {2 Indexes and validators} *)

val ensure_index :
  ?partial:Bson.t -> ?expire_after:float -> t -> ?tx:session -> collection -> name:string -> keys:Bson.t -> unique:bool -> sparse:bool -> unit
(** Does nothing if there is this index already. Others write while it is built, except for a [unique] one. If the process ends
    meanwhile, it is built when the database is opened again. One that is made in a transaction is built in it.
    @param partial only documents that match are in it
    @param expire_after documents are removed so many seconds after the date in the field *)

val create_index : t -> ?tx:session -> collection -> Query.Key.spec -> unit
val drop_index : t -> ?tx:session -> collection -> name:string -> unit
val indexes : collection -> Query.Key.spec list
val index_names : collection -> string list
val validator : collection -> Bson.t option

val set_validator : t -> ?tx:session -> collection -> Bson.t option -> unit
(** A selector that every document has to match, as [{$jsonSchema: …}]. One that did not match before may stay so. *)

val expire : t -> unit
(** Removes what has expired, as happens every minute by itself. *)

(** {2 Operation} *)

val backup : t -> ?compact:bool -> string -> unit
(** The state of this moment, into a new directory that can be opened as a database. Others go on writing. *)

val usage : t -> Store.usage
type sizes = { documents : int; bytes : int; index_bytes : (string * int) list }

val sizes : t -> collection -> sizes
(** What it takes in the file. *)

val sync : t -> unit
(** Writes out what [No_sync] has not. *)

val oplog_lsn : t -> int64
val oplog_floor : t -> int64
(** The newest and the oldest entry; 0 without any. *)

val oplog_tail : t -> from_lsn:int64 -> limit:int -> Oplog.entry list
(** What comes after [from_lsn]. *)

val oplog_apply : t -> Oplog.entry list -> unit
(** What was written elsewhere. The entries become part of the log here with their numbers, in the same transaction, so
    {!oplog_lsn} says how far it has got, whenever it was interrupted. *)
