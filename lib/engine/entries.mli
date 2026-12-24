(** What a document has in the indexes of its collection. That is looked up first, for what is refused has to be refused before
    anything is written, and put there once the document is. *)

type work = [ `W ] Catalog.work

type t
(** What one document gains there and loses. *)

val none : t

val ids : _ Catalog.work -> Catalog.collection -> Catalog.index -> Beside.ids

val decode : Catalog.index -> Raw.t -> Bson.t
(** Of a document at least what the index has of it. *)

val of_record : Catalog.index -> Bson.t -> Index.entries
(** Of a document that has these. *)

val of_raw : Catalog.index -> Raw.t -> string * Bson.t * Index.entries
(** Its key, what is read of it, and its entries.
    @raise Query.Refused.Refused if the index can have none of it: then with the whole document *)

val of_new : work -> Catalog.collection -> check:bool -> id:string -> Bson.t Lazy.t -> encoded:string -> t
(** [id] is the key under which it is going to lie. Often its bytes are enough.
    @param check whether another document may have a key already
    @raise Query.Refused.Refused if an index cannot have it, or has its key already and may have that only once *)

val of_change :
  work -> Catalog.collection -> check:bool -> id:string -> ?before:Bson.t -> ?after:Bson.t * string Lazy.t -> ?rows:Measured.t Lazy.t -> unit -> t
(** The same of one that is not new, and lies there still as it was before. What it becomes is given as its bytes, too.
    @param rows all by which a bucket has become another *)

val guarded : t -> (Catalog.index * string) list
(** The keys that it gains where each may be there only once. *)

val with_key : work -> Catalog.index -> string -> string Seq.t
(** The ids of the documents that have it. *)

val write : Catalog.t -> work -> Catalog.collection -> id:string -> t -> unit
val forget : t -> unit
(** The new document has been refused after all. *)

val duplicate : work -> Query.Key.spec -> Bson.t list -> 'a
(** @raise Query.Refused.Refused and leaves in the work which index it was, and which key *)

(** {2 An index that is new} *)

val fill : Catalog.t -> work -> Catalog.collection -> Catalog.index -> from:string -> most:int -> string option
(** Gives it the entries of documents that are there already, and says where to go on. *)

val enter_again : Catalog.t -> work -> Catalog.collection -> Catalog.index -> string -> unit
(** The entries of the document with this key, some or all of which may be there. *)

val has_twice : work -> Catalog.collection -> Catalog.index -> key:string -> id:string -> 'a
(** @raise Query.Refused.Refused as the document that was there before does. *)
