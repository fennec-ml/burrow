(** What an index is, and the keys it has for a document. Both the collections in memory and those on disk use this. *)

type field = { name : string; path : Path.t; down : bool; is_place : bool }

type kind =
  | Ordered
  | Hashed  (** ordered like the others here, but it takes no arrays, as in MongoDB *)
  | Sphere  (** [2dsphere]: it has the cells in which the places of a document are, as {!Placed} says *)
  | Plane  (** [2d], likewise *)
  | Wildcard  (** [$**], which can be declared and helps no query *)
  | Text  (** the texts of a document, see {!Text_index} *)

type spec = private {
  name : string;
  keys : Bson.t;  (** as declared: [{email: 1}] *)
  kind : kind;
  fields : field list;  (** the ordinary ones, of a [Text] *)
  unique : bool;
  prepare_unique : bool;  (** no document comes any more that has a key of another, but there can be some that do *)
  sparse : bool;  (** says nothing of a document without any of the fields *)
  partial : (Bson.t * Matcher.t) option;  (** speaks only of documents that match *)
  expire_after : float option;  (** a document goes so many whole seconds after the date in its field *)
  frame : Cell.frame;  (** what its places are on *)
  text : Text_index.t option;  (** if it is a [Text] *)
  options : (string * Bson.t) list;  (** what was said of its places or texts, or of the fields that a wildcard stands for *)
  hidden : bool;  (** no query uses it, but it is kept, and what is [unique] stays so *)
  listed : (string * bool) list;  (** what means nothing and is listed as it was given: [background], and that it is not [sparse] *)
  collation : Collation.t option;  (** its keys have the sort keys of texts, and its [partial] compares by it *)
}

val spec :
  ?unique:bool -> ?prepare_unique:bool -> ?sparse:bool -> ?partial:Bson.t -> ?expire_after:float -> ?options:(string * Bson.t) list -> ?hidden:bool ->
  ?listed:(string * bool) list -> ?collation:Collation.t -> ?stored:bool -> name:string -> Bson.t -> spec
(** [options] are those of places: [2dsphereIndexVersion]; [bits], [min] and [max]; those of texts: [weights], [default_language], [language_override]; and the
    [wildcardProjection].
    @param stored see {!Text_index.make}
    @raise Refused.Refused for all that MongoDB does not take *)

val option_names : string list

val description : spec -> (string * Bson.t) list
(** As [listIndexes] gives it, and [createIndexes] takes it. *)

val of_description : ?stored:bool -> Bson.t -> spec

val known : spec -> spec list -> bool
(** Whether this very index is among them, or the one that every collection has on its [_id].
    @raise Refused.Refused if another has its name, or its keys *)

val most : int
(** As many can a collection of MongoDB have, with the one on its [_id]. *)

val check_number : of_:string -> before:int -> spec list -> unit
(** Of those that a collection is to have besides so many.
    @raise Refused.Refused if they would be more than the {!most} *)

val id : spec
(** The one of the [_id], which says nothing of being unique, as in MongoDB. *)

val id_in : ?name:string -> Collation.t option -> spec
(** That of a collection with this collation. Only that of a clustered one can have another name. *)

val is_unique : spec -> bool
(** Whether no two documents can have the same key, as with [unique] and for the [_id]. *)

val guards : spec -> bool
(** Whether a document is refused that would have the same key as another: one is unique, or is to become so. *)

val leads_to : ?collation:Collation.t -> string -> spec -> bool
(** Whether this field is the first one, and each value that a document has there leads to it, as the collation has them. *)

(** {2 What an index has for a document} *)

val key : spec -> Bson.t list -> string
(** That of an entry with these values, one for each field: as {!Key_codec.encode} has them one behind the other, turned around where a
    field goes down. If they are fewer it is what all keys begin with that have them. *)

type entries = {
  keys : string list;  (** distinct, in order; none for a document that the index says nothing of *)
  arrays : int list;
      (** {!Path.arrays} of each field, or nothing if there are none. Of an array the index knows the elements and not the whole. *)
}

val entries : spec -> Bson.t -> entries
(** @raise Refused.Refused for two arrays side by side, which no index can hold *)

val none : entries

val key_of_term : string
(** What the entry of a term begins with. A text index has these beside its own ones only if it {!guards} them. *)

val minus : string list -> string list -> string list
(** The keys that only the first has, both in order. *)

val values : spec -> Bson.t -> of_key:(string -> bool) -> Bson.t list
(** What the first of a document's keys that passes was made of: a value for each field. *)

val named : spec -> Bson.t list -> (string * Bson.t) list
(** These values with the names that the keys of the index have. In the place of its texts a text index has a term and its score. *)

val duplicate : spec -> Bson.t list -> 'a
(** Another document has this key already, which was made of these values.
    @raise Refused.Refused with 11000 *)

val reads : spec -> string list option
(** The top-level fields of a document that its entries depend on; [None] if that is all of it. *)

val text_document : spec -> Text_index.t -> id:string -> Bson.t -> Text_index.document option
(** What a text index is given of one, if it speaks of it.
    @raise Refused.Refused for an array in an ordinary field, and as {!Text_index.type-t.size} *)

val text_change : spec -> Text_index.t -> id:string -> ?before:Bson.t -> ?after:Bson.t -> unit -> Text_index.document option option
(** What it has to have of a document from now on, if that is something else than before. *)

val untouched : spec -> Bson.t -> Bson.t -> bool
(** Whether an update left alone all that the index looks at. Says no when in doubt. *)
