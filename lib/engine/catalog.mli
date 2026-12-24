(** Which collections and indexes there are, on disk and in memory, and the transaction that everything else works in. *)

type table

type index = {
  spec : Query.Key.spec;  (** what its entries are, which in a time series are of the buckets *)
  shown : Query.Key.spec;  (** as it was asked for *)
  of_rows : bool;  (** in a time series: not of the buckets as they are but of the measurements in them, see {!Measured} *)
  table : table;  (** the encoded key and the document's id, to that id; see {!to_read} *)
  number : int;  (** of the table *)
  made : int;  (** another number each time it is made or emptied, for what is only so in this one, as the numbers that texts give to documents *)
  mutable arrays : int list;
      (** of each field, where on the way there are arrays in some documents, as {!Query.Path.arrays} says it. Such a document has
          several entries. *)
  mutable cut : bool;  (** some key may have been too long for LMDB, and is kept as its beginning and a hash then *)
  mutable ready : bool;  (** not while it is being built: it is written to but not asked *)
  mutable building : Filling.t option;  (** and then this is told of each document that is written *)
  blocks : Blocks.t Lazy.t option;  (** instead of entries it has columns, and this is for whoever writes *)
}

type collection = {
  name : string;
  mutable records : Store.db option;  (** the encoded [_id] to the document, as long as it is listed *)
  mutable number : int;  (** of this table *)
  mutable listed : bool;
  mutable life : int;  (** goes up when it is dropped, for who still holds on to what it was *)
  mutable long_ids : bool;  (** as [cut], for the ids *)
  mutable indexes : index list;
  mutable collation : Query.Collation.t option;
      (** what texts are compared by where nothing else is said, and the documents ordered by, as their [_id]s are; it never changes *)
  mutable validation : Validation.t option;
  mutable kind : Kind.t;  (** see {!val:kind} *)
  mutable images : bool;  (** the log has its documents as they were, too, for change streams that ask for that *)
  mutable storage : Bson.t option;  (** see {!Create_options.storage} *)
  mutable uuid : string;  (** 16 bytes, others each time it is made *)
  live : Live.t;  (** who observes it *)
  bell : Bell.t;  (** is rung when something was written into it *)
  logged : int Atomic.t;  (** no later entry of the log is about it. See {!Commits.nothing_since} *)
  still : collection option Atomic.t;  (** what those find who only read, see {!seen} *)
  since : int;  (** of such a one, the number of the change that has made it, and otherwise -1 *)
}

type t

exception Other_format of string
(** The files are of another version of Burrow, or not Burrow's. *)

val open_ : bell:Bell.t -> Store.t -> _ Store.txn -> t option
(** [None] if there is nothing yet, and then it is to be {!make}.
    @param bell is rung for all collections
    @raise Other_format *)

val make : [ `W ] Store.txn -> unit

val of_draft : [ `W ] Store.txn -> t
(** That of a {!Store.draft}, which is one's own: it changes with what is written there, and nobody else sees that. *)

(** {2 Working in a transaction} *)

type hint = {
  on : string;  (** a collection *)
  index : string;  (** the one of its indexes that is to be used *)
  min : Bson.t option;  (** from this key of the index, as {!Query.Key.key} takes it *)
  max : Bson.t option;  (** up to and without this one *)
  collation : Query.Collation.t option;  (** the one of the query, by which these are meant *)
}

type late = { enter : Bson.t -> unit; pack : unit -> unit }
(** Measurements of a time series that wait for their buckets, for each time a bucket is written it is written as a whole: one more of
    them, and all of them to their places. *)

type guard = {
  document : collection -> string -> unit;  (** is asked before the document under this key is written, or goes *)
  value : collection -> index -> string -> unit;  (** and for each key that it gains in an index that has each only once *)
}

type +'m work = {
  txn : 'm Store.txn;
  catalog : t;  (** the one that goes with it: whoever only reads has one that never changes *)
  mutable created : (collection * Store.db) list;  (** the collections that only this transaction knows so far, with their tables *)
  mutable gone : (collection * [ `Dropped | `Replaced ]) list;
      (** those that it has dropped, or put another one in the place of: it cannot use them any more *)
  mutable kinds : (collection * Kind.t) list;  (** those that this transaction has changed *)
  mutable built : index list;  (** as [created] *)
  mutable late : (collection * late) list;  (** see {!pack} *)
  mutable log : Oplog.added;
  mutable touched : (collection * Live.written list option) list;
      (** the collections that it writes to; and what it writes, the latest first, if somebody has observed it from the
          beginning and it is not too much *)
  mutable kept : int;  (** how many changes these are *)
  mutable texts : Text_writer.t;  (** see {!write_texts} *)
  mutable undo : (unit -> unit) list;  (** if it is given up *)
  mutable after : (unit -> unit) list;  (** once it is on disk *)
  mutable pace : (unit -> unit) option;  (** called again and again while it reads or writes many documents *)
  mutable effort : Effort.t option;  (** who wants to know what was read *)
  mutable hint : hint option;
  mutable clash : (Query.Key.spec * Bson.t list) option;  (** what the last duplicate was one of: the index and its key *)
  mutable invalid : Bson.t option;  (** the last document that the validation did not take *)
  mutable misfit : (Bson.t -> unit) option;  (** who wants to know of those that it took all the same *)
  mutable unchecked : bool;  (** documents are written without validation *)
  mutable verbatim : bool;  (** empty timestamps in them stay empty *)
  mutable guard : guard option;  (** who may have something against what is written *)
  mutable written : int;  (** documents, since somebody has read *)
  mutable gathered : (index * Filling.t) list;  (** see {!val:gathered} *)
  mutable columns : (index * Store.db) list;  (** the indexes of columns in which documents were noted, with the tables where these lie *)
  mutable notes : int;  (** how many, since {!pack_columns} *)
  mutable altered : collection list;  (** those that are not as they were before, or are not there any more *)
}
  constraint 'm = [< `R | `W ]

val work : t -> ?log:Oplog.added -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?hint:hint -> 'm Store.txn -> 'm work
val keep_pace : _ work -> unit
(** For each document that is written, and each batch that is read. *)

val claim : _ work -> collection -> string -> unit
(** Asks the [guard], if there is one, for a document. *)

val claim_value : _ work -> collection -> index -> string -> unit

val changed : [ `W ] work -> collection -> (unit -> Live.written) -> unit
(** For those who observe the collection or wait for something in it. They hear of it when it is committed. If there are none, nobody asks what it is. *)

val is_about : [ `W ] work -> collection -> unit
(** Something else than its documents: whoever reads the log has to look. *)

val is_there : _ work -> collection -> bool
(** Also if it is this transaction that has made it. *)

val changed_much : [ `W ] work -> collection -> unit
(** In a way that would take long to say here. {!Commits} finds it out if somebody wants to know. *)

val write_texts : _ work -> unit
(** What was written of texts can be searched. To be called before that, and at the end of the transaction. *)

val table : _ work -> collection -> Store.db option
(** @raise Query.Refused.Refused (263) if it is [gone] *)

val accompanied : 'm work -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?hint:hint -> ('m work -> 'a) -> 'a
(** With these and no others as long as it takes. *)

val kind : _ work -> collection -> Kind.t

val series : _ work -> collection -> Kind.series option
(** If it is one, its documents are buckets, and those that are asked of it are {!Unpacked}. *)

val usable : _ work -> index -> bool
val index_named : collection -> string -> index option

(** {2 What waits}

    Where many documents are written one after the other, their entries are not put into the index one by one, where each would
    look for its place from the root. They wait until somebody reads or the transaction ends, and go there in the order of their
    keys. Measurements of a time series wait too, for others that go into the same bucket. *)

val gathered : [ `W ] work -> index -> Filling.t
(** Where entries wait. *)

val settle : _ work -> unit
(** Now all is there. This writes, so it comes before a scan is opened and not while one goes on. *)

val pack : _ work -> unit
(** The measurements only. The log has to be told of the buckets before it ends. *)

val put_down : ?only:(index -> bool) -> _ work -> unit
(** The entries only, or those of some indexes: for {!Packing}, which has to find the buckets. *)

val is_settled : _ work -> index -> bool
(** Whether none wait. *)

val to_read : _ work -> index -> Store.db
(** Raises [Invalid_argument] if some still do. *)

val to_write : index -> Store.db
(** For whoever puts entries there directly. None may be waiting. *)

val fresh : t -> _ Store.txn -> bool
(** Whether the catalog is still as this one, or another process has changed it. *)

val reload : t -> _ Store.txn -> unit
(** The tables are opened in this transaction, which has to {!Store.share_tables} then. *)

val announce : t -> [ `W ] work -> unit
(** Has the other processes do that. All here that changes the catalog does it. *)

(** {2 Reading while it changes}

    A writer changes the catalog and its collections. To read can take long, in another domain or with others going on in between, and so it is done with
    copies that nobody changes, and that are good to its end. So are the tables: a transaction sees in them what was there when it began, also if they were
    emptied since and have the documents of another collection now. *)

val still : t -> t
(** As it is once the last transaction that has changed it is committed: that of a transaction which begins now. *)

val show : t -> collection list -> unit
(** These are another way now, which is committed. Who begins to read after this finds them so. *)

val seen : t -> collection -> collection
(** What there is under the name of a collection in such a catalog, whichever of them this one is from. In that of a writer it is the collection itself. *)

val at_rest : collection -> collection
(** As the last of them has it, for a question outside of any transaction: the collection itself may be changing in another domain. *)

(** {2 Collections} *)

val collection : t -> string -> collection
(** Nothing is written for a new one before its first document. *)

val passing : t -> string -> collection
(** One that nobody else will ever ask for: when the transaction that makes it is over, it is dropped or has another name. *)

val existing : t -> string -> collection option
(** A listed one. *)

val find : _ work -> string -> collection option
(** One that is there in this transaction, which may have made it itself, or dropped it. *)

val all : t -> collection list
(** The listed ones, by name. *)

val named : t -> collection list
(** Also those that are not there, but that somebody has asked for. *)

val asked : t -> collection list
(** In a draft, only what somebody has asked for. *)

val create : t -> [ `W ] work -> collection -> Store.db
(** Its table, made now if it is not listed. It is once the transaction is committed. *)

val drop : t -> [ `W ] work -> collection -> unit
(** The [collection] stays usable for later transactions, and comes back with the next document. *)

val rename : t -> [ `W ] work -> collection -> collection -> unit
(** The other, which is not there or was just dropped, takes its tables, and this one is not there any more. Nothing is copied. *)

val lies : t -> _ Store.txn -> collection -> Store.db option
(** Where its documents were in a state that this catalog has gone through. A time series has none: what lies there are buckets. *)

val numbered : t -> int -> Store.db option
(** The table of the documents of a collection, by the number that it had in such a state. *)

val is_own : collection -> bool
(** Whether it is one that a draft has made, or that is not there. *)

val is_same : t -> _ Store.txn -> _ Store.txn -> bool
(** Whether nothing about any collection has changed between two states. *)

val definition : t -> _ Store.txn -> string -> Bson.t option
(** What a collection was made with, its indexes among it, to be compared with that of another state. *)

val set_collation : t -> [ `W ] work -> collection -> Query.Collation.t option -> unit
(** When it is made, before anything else: its [_id]s and its validation go by it. *)

val set_validation : t -> [ `W ] work -> collection -> Validation.t option -> unit
val set_images : t -> [ `W ] work -> collection -> bool -> unit
val set_storage : t -> [ `W ] work -> collection -> Bson.t option -> unit
val set_kind : t -> [ `W ] work -> collection -> Kind.t -> unit

val set_uuid : [ `W ] work -> collection -> string -> unit
(** Before it is made. *)

val note_long_ids : t -> [ `W ] work -> collection -> unit

type tally = { next : int;  (** the number for the next document *) bytes : int  (** of all documents *) }
(** What is counted of a collection if its kind needs that. *)

val tally : t -> _ work -> collection -> tally
val set_tally : t -> [ `W ] work -> collection -> tally -> unit

(** {2 Indexes} *)

val add_index : t -> [ `W ] work -> collection -> Query.Key.spec -> ready:bool -> index
(** Empty. What is written from now on goes into it. If it is to be [ready], it is so for others once the transaction is on disk. *)

val empty_index : t -> [ `W ] work -> collection -> index -> index
(** The same one with nothing in it, to be filled again before the transaction ends. *)

val has : _ work -> collection -> index -> bool
(** Whether it is still there as it was made, for who comes back to it. Another one can have its table and its name by now. *)

val drop_index : t -> [ `W ] work -> collection -> index -> unit
val set_ready : t -> [ `W ] work -> collection -> index -> unit

val set_spec : t -> [ `W ] work -> collection -> index -> Query.Key.spec -> unit
(** For an index that is ready, and a description that wants the same entries. As in {!add_index} it is the one that is shown. *)

val knows : index -> arrays:int list -> cut:bool -> bool
(** Whether a document with such entries is nothing new to it. *)

val note : [ `W ] work -> t -> collection -> index -> arrays:int list -> cut:bool -> unit
(** Remembers those that hold and were not known. *)

(** {2 What is known of paths}

    An index on [$**] has too many of them to say it here. It is with its entries, see {!Query.Key.note}. *)

val noted : 'm work -> index -> string -> int
(** What {!Query.Wildcard.note} has said of a path in any document so far. *)

val all_noted : 'm work -> index -> int Seq.t
val note_path : [ `W ] work -> index -> string * int -> unit

val on_path : 'm work -> index -> Query.Key.view -> index option
(** Of an index on [$**] what {!Query.Key.on_path} makes of it: to read it, and not to be written or kept. *)

(** {2 Indexes of columns} *)

val note_document : [ `W ] work -> collection -> index -> id:string -> string -> unit
(** What {!Blocks} has to know of the document with this key. *)

val some_notes : int ref
(** There can always be so many, and some more in a large collection. *)

val pack_some : [ `W ] work -> index -> Blocks.t -> documents:Store.db -> bool
(** If there are too many notes some of them go into the blocks. Whether there are still too many. *)

val pack_columns : [ `W ] work -> unit
(** The same for all that were written to, until there are not. To be called at the end of the transaction, and now and then in a long one. *)
