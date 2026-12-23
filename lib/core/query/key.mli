(** What an index is, and the keys it has for a document. Both the collections in memory and those on disk use this. *)

type field = { name : string; path : Path.t; down : bool }

type kind =
  | Ordered
  | Hashed  (** ordered like the others here, but it takes no arrays, as in MongoDB *)
  | Sphere  (** [2dsphere], which can be declared; places are found by looking at every document *)
  | Plane  (** [2d], likewise *)
  | Wildcard  (** [$**], likewise: it helps no query *)

type spec = private {
  name : string;
  keys : Bson.t;  (** as declared: [{email: 1}] *)
  kind : kind;
  fields : field list;
  unique : bool;
  sparse : bool;  (** says nothing of a document without any of the fields *)
  partial : (Bson.t * Matcher.t) option;  (** speaks only of documents that match *)
  expire_after : float option;  (** a document goes so many whole seconds after the date in its field *)
}

val spec : ?unique:bool -> ?sparse:bool -> ?partial:Bson.t -> ?expire_after:float -> name:string -> Bson.t -> spec
(** @raise Refused.Refused for all that MongoDB does not take, and for [text], which Burrow does not have *)

val description : spec -> (string * Bson.t) list
(** As [listIndexes] gives it, and [createIndexes] takes it. *)

val of_description : Bson.t -> spec

val known : spec -> spec list -> bool
(** Whether this very index is among them, or the one that every collection has on its [_id].
    @raise Refused.Refused if another has its name, or its keys *)

val of_document : spec -> Bson.t -> Bson.t list list
(** {!Path.tuples} of the fields. Distinct, in order; none for a document that the index says nothing of.
    @raise Refused.Refused for two arrays side by side, which no index can hold *)

val arrays : spec -> Bson.t -> int list
(** {!Path.arrays} of the fields, or nothing if there are none. The index knows the elements of an array, and not it. *)
