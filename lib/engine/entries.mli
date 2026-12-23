(** What a document has in the indexes of its collection. That is looked up first, for what is refused has to be refused before
    anything is written, and put there once the document is. *)

type work = [ `W ] Catalog.work

type t
(** What one document gains there and loses. *)

val of_new : work -> Catalog.collection -> id:string -> Bson.t Lazy.t -> encoded:string -> t
(** [id] is the key under which it is going to lie. Often its bytes are enough.
    @raise Query.Refused.Refused if an index cannot have it, or has its key already and may have that only once *)

val of_change : work -> Catalog.collection -> check:bool -> id:string -> ?before:Bson.t -> ?after:Bson.t -> unit -> t
(** @param check whether another document may have a key already *)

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
