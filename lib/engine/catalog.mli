(** Which collections and indexes there are, on disk and in memory, and the transaction that everything else works in. *)

type table

type index = {
  spec : Query.Key.spec;
  table : table;  (** the encoded key and the document's id, to that id; see {!to_read} *)
  mutable arrays : int list;
      (** of each field, where on the way there are arrays in some documents, as {!Query.Path.arrays} says it. Such a document has
          several entries. *)
  mutable cut : bool;  (** some key was too long for LMDB and is kept as its beginning and a hash *)
  mutable ready : bool;  (** not while it is being built: it is written to but not asked *)
  mutable building : Filling.t option;  (** and then this is told of each document that is written *)
}

type collection = {
  name : string;
  mutable records : Store.db option;  (** the encoded [_id] to the document, once there has been one *)
  mutable listed : bool;
  mutable life : int;  (** goes up when it is dropped, for who still holds on to what it was *)
  mutable long_ids : bool;  (** as [cut], for the ids *)
  mutable indexes : index list;
  mutable validation : Validation.t option;
  mutable kind : Kind.t;  (** see {!val:kind} *)
  mutable uuid : string;  (** 16 bytes, others each time it is made *)
  live : Live.t;  (** who observes it *)
}

type t

exception Other_format of string
(** The files are of another version of Burrow, or not Burrow's. *)

val open_ : Store.t -> t

(** {2 Working in a transaction} *)

type hint = {
  on : string;  (** a collection *)
  index : string;  (** the one of its indexes that is to be used *)
  min : Bson.t option;  (** from this key of the index, as {!Query.Key.key} takes it *)
  max : Bson.t option;  (** up to and without this one *)
}

type +'m work = {
  txn : 'm Store.txn;
  mutable created : (collection * Store.db) list;  (** the collections that only this transaction knows so far, with their tables *)
  mutable kinds : (collection * Kind.t) list;  (** those that this transaction has changed *)
  mutable built : index list;  (** as [created] *)
  mutable changes : (collection * Live.written) list;  (** the latest first *)
  mutable undo : (unit -> unit) list;  (** if it is given up *)
  mutable after : (unit -> unit) list;  (** once it is on disk *)
  mutable pace : (unit -> unit) option;  (** called again and again while it reads or writes many documents *)
  mutable effort : Effort.t option;  (** who wants to know what was read *)
  mutable hint : hint option;
  mutable clash : (Query.Key.spec * Bson.t list) option;  (** what the last duplicate was one of: the index and its key *)
  mutable invalid : Bson.t option;  (** the last document that the validation did not take *)
  mutable unchecked : bool;  (** documents are written without validation *)
  mutable verbatim : bool;  (** empty timestamps in them stay empty *)
  mutable written : int;  (** documents, since somebody has read *)
  mutable gathered : (index * Filling.t) list;  (** see {!val:gathered} *)
}
  constraint 'm = [< `R | `W ]

val work : 'm Store.txn -> 'm work
val keep_pace : _ work -> unit
(** For each document that is written, and each batch that is read. *)

val changed : [ `W ] work -> collection -> ?before:Bson.t -> ?after:Bson.t -> unit -> unit
(** For those who observe it, who hear of it when it is committed. *)

val table : _ work -> collection -> Store.db option
val kind : _ work -> collection -> Kind.t
val usable : _ work -> index -> bool

(** {2 Entries of indexes that wait}

    Where many documents are written one after the other, their entries are not put into the index one by one, where each would
    look for its place from the root. They wait until somebody reads or the transaction ends, and go there in the order of their
    keys. *)

val gathered : [ `W ] work -> index -> Filling.t
(** Where they wait. *)

val settle : _ work -> unit
(** Now they are there. This writes, so it comes before a scan is opened and not while one goes on. *)

val to_read : _ work -> index -> Store.db
(** @raise Invalid_argument if some still wait *)

val to_write : index -> Store.db
(** For whoever puts entries there himself. None may be waiting. *)

val fresh : t -> _ Store.txn -> bool
(** Whether the catalog is still as this one, or another process has changed it. *)

val reload : t -> [ `W ] Store.txn -> unit
(** The transaction has to be committed: the tables are opened in it. *)

(** {2 Collections} *)

val collection : t -> string -> collection
(** Nothing is written for a new one before its first document. *)

val existing : ?within:_ work -> t -> string -> collection option
(** A listed one, or one that this transaction has made. *)

val all : t -> collection list
(** The listed ones, by name. *)

val create : t -> [ `W ] work -> collection -> Store.db
(** Its table, made now if it is not listed. It is once the transaction is committed. *)

val drop : t -> [ `W ] work -> collection -> unit
(** The [collection] stays usable, and comes back with the next document. *)

val rename : t -> [ `W ] work -> collection -> collection -> unit
(** Copies it all into the other, which is not there or was just dropped, and drops it. *)

val set_validation : t -> [ `W ] work -> collection -> Validation.t option -> unit
val set_kind : t -> [ `W ] work -> collection -> Kind.t -> unit
val note_long_ids : t -> [ `W ] work -> collection -> unit

type tally = { next : int;  (** the number for the next document *) bytes : int  (** of all documents *) }
(** What is counted of a collection if its kind needs that. *)

val tally : t -> _ work -> collection -> tally
val set_tally : t -> [ `W ] work -> collection -> tally -> unit

(** {2 Indexes} *)

val add_index : t -> [ `W ] work -> collection -> Query.Key.spec -> ready:bool -> index
(** Empty. What is written from now on goes into it. If it is to be [ready], it is so for others once the transaction is on disk. *)

val drop_index : t -> [ `W ] work -> collection -> index -> unit
val set_ready : t -> [ `W ] work -> collection -> index -> unit

val set_spec : t -> [ `W ] work -> collection -> index -> Query.Key.spec -> unit
(** For an index that is ready, and a description that wants the same entries. *)

val knows : index -> arrays:int list -> cut:bool -> bool
(** Whether a document with such entries is nothing new to it. *)

val note : [ `W ] work -> t -> collection -> index -> arrays:int list -> cut:bool -> unit
(** Remembers those that hold and were not known. *)
