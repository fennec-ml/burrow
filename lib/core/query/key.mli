(** What an index is, and the keys it has for a document. Both the collections in memory and those on disk use this. *)

type field = { name : string; path : Path.t; down : bool; is_place : bool }

type kind =
  | Ordered
  | Hashed  (** ordered like the others here, but it takes no arrays, as in MongoDB *)
  | Sphere  (** [2dsphere]: it has the cells in which the places of a document are, as {!Placed} says *)
  | Plane  (** [2d], likewise *)
  | Wildcard  (** [$**], which can be declared and helps no query *)

type spec = private {
  name : string;
  keys : Bson.t;  (** as declared: [{email: 1}] *)
  kind : kind;
  fields : field list;
  unique : bool;
  prepare_unique : bool;  (** no document comes any more that has a key of another, but there can be some that do *)
  sparse : bool;  (** says nothing of a document without any of the fields *)
  partial : (Bson.t * Matcher.t) option;  (** speaks only of documents that match *)
  expire_after : float option;  (** a document goes so many whole seconds after the date in its field *)
  frame : Cell.frame;  (** what its places are on *)
  options : (string * Bson.t) list;  (** what was said of them *)
  hidden : bool;  (** no query uses it, but it is kept, and what is [unique] stays so *)
  background : bool option;  (** means nothing any more, and is listed as it was given *)
}

val spec :
  ?unique:bool -> ?prepare_unique:bool -> ?sparse:bool -> ?partial:Bson.t -> ?expire_after:float -> ?options:(string * Bson.t) list -> ?hidden:bool -> ?background:bool ->
  name:string -> Bson.t -> spec
(** [options] are those of places: [2dsphereIndexVersion]; [bits], [min] and [max].
    @raise Refused.Refused for all that MongoDB does not take, and for [text], which Burrow does not have *)

val description : spec -> (string * Bson.t) list
(** As [listIndexes] gives it, and [createIndexes] takes it. *)

val of_description : Bson.t -> spec

val known : spec -> spec list -> bool
(** Whether this very index is among them, or the one that every collection has on its [_id].
    @raise Refused.Refused if another has its name, or its keys *)

val id : spec
(** The one of the [_id], which says nothing of being unique, as in MongoDB. *)

val is_unique : spec -> bool
(** Whether no two documents can have the same key, as with [unique] and for the [_id]. *)

val guards : spec -> bool
(** Whether a document is refused that would have the same key as another: one is unique, or is to become so. *)

(** {2 What an index has for a document} *)

val key : spec -> Bson.t list -> string
(** That of an entry with these values, one for each field: as {!Key_codec.encode} has them one behind the other, turned around where a
    field goes down. *)

type entries = {
  keys : string list;
      (** distinct, in order; none for a document that the index says nothing of *)
  arrays : int list;
      (** {!Path.arrays} of each field, or nothing if there are none. Of an array the index knows the elements and not the whole. *)
}

val entries : spec -> Bson.t -> entries
(** @raise Refused.Refused for two arrays side by side, which no index can hold *)

val none : entries

val minus : string list -> string list -> string list
(** The keys that only the first has, both in order. *)

val values : spec -> Bson.t -> of_key:(string -> bool) -> Bson.t list
(** What the first of a document's keys that passes was made of: a value for each field. *)

val reads : spec -> string list option
(** The top-level fields of a document that its entries depend on; [None] if that is all of it. *)

val untouched : spec -> Bson.t -> Bson.t -> bool
(** Whether an update left alone all that the index looks at. Says no when in doubt. *)
