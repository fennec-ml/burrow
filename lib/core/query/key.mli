(** What an index is, and the keys it has for a document. Both the collections in memory and those on disk use this.

    {[
      let by_tag = Query.Key.spec ~name:"by_tag" Bson.(doc [ ("tags", int 1); ("at", int (-1)) ]) in
      Query.Key.rows by_tag Bson.(doc [ ("tags", array [ str "a"; str "b" ]); ("at", int 7) ]) (* ["a", 7] and ["b", 7] *)
    ]} *)

type field = { name : string; path : Path.t; down : bool; is_place : bool }

type kind = Key_pattern.kind =
  | Ordered
  | Hashed  (** ordered like the others here, but it takes no arrays, as in MongoDB *)
  | Sphere  (** [2dsphere]: it has the cells in which the places of a document are, as {!Placed} says *)
  | Plane  (** [2d], likewise *)
  | Wildcard  (** [$**], an entry for each path that a document has, see {!module-Wildcard} *)
  | Text  (** the texts of a document, see {!Text_index} *)
  | Columns  (** some fields of all documents side by side. It leads to no document, and has no entries *)

(** What of an index on [$**] is looked at. *)
type view =
  | Values of string  (** the values at this path *)
  | Below of string  (** and all that is below it: there is an entry if the path leads to anything *)
  | Beginning  (** the fields that come before the paths, whatever these are *)
(** @canonical Burrow_core.Query.Key.view *)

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
  listed : (string * Bson.t) list;  (** what means nothing and is listed as it was given, as [background], [storageEngine], or that it is not [sparse] *)
  collation : Collation.t option;  (** its keys have the sort keys of texts, and its [partial] compares by it *)
  wildcard : wildcard option;  (** if it is one, or a part of one *)
  columns : Path.t array;  (** the fields of one of [Columns], each once, and always in the same order *)
}
(** @canonical Burrow_core.Query.Key.spec *)

and wildcard = private {
  paths : Wildcard.t;
  before : int;  (** so many ordinary fields come before the paths *)
  part : part option;  (** if this is {!on_path}, and not the index as it was declared *)
}

and part = private {
  whole : spec;  (** the index itself *)
  view : view;
  at : string list;  (** the paths under which its entries have what is looked for, see {!Wildcard.val-place} *)
}

val spec :
  ?unique:bool -> ?prepare_unique:bool -> ?sparse:bool -> ?partial:Bson.t -> ?expire_after:float -> ?options:(string * Bson.t) list -> ?hidden:bool ->
  ?collation:Collation.t -> ?stored:bool -> ?of_series:bool -> name:string -> Bson.t -> spec
(** [options] are the {!option_names}: those of places, [2dsphereIndexVersion], [bits], [min] and [max]; those of texts, [weights], [default_language] and
    [language_override]; the [wildcardProjection]; and what is only listed.
    @param stored it is one that was made before, and is not looked at for mistakes. See also {!Text_index.make}
    @param of_series of a time series, which has none on the [_id] from the beginning: there it is one as any other
    @raise Refused.Refused for all that MongoDB does not take, but for what {!check_build} finds *)

val option_names : string list

val filter : ?collation:Collation.t -> Bson.t -> Bson.t * Matcher.t
(** A [partialFilterExpression].
    @raise Refused.Refused if it is no selector, or asks something that no index can be asked, as [$expr] *)

val projection : (string * Bson.t) list -> (string * Bson.t) list -> (string * Bson.t) list
(** Of the keys of an index and what was said of it the [wildcardProjection], if there is one.
    @raise Refused.Refused if it is wrong or an index with these keys has none, and one of [Columns] without it *)

val can_be_partial : Bson.t * Matcher.t -> bool
(** Whether an index can go by it: nothing in it says no. *)

val check_name : ?of_series:bool -> name:string -> Bson.t -> unit
(** The name of an index with these keys.
    @raise Refused.Refused for [*], say, which means all of them, or for [_id_] if they are not [{_id: 1}] *)

val is_on_id : ?of_series:bool -> Bson.t -> bool
(** Whether these are the keys of {!val-id}. *)

val says_nothing : string * Bson.t -> bool
(** Whether this field may stand in the description of that one: its keys, a name, a version or a collation. *)

val seconds : Bson.t -> float option
(** What [expireAfterSeconds] says. *)

(** {3 Refusals to which a server adds what the client has said} *)

val no_filter : string
(** That no index {!can_be_partial} so. *)

val one_date : string
(** That one that expires can have only one field. *)

val check_build : spec -> unit
(** What MongoDB finds only when it begins to build one: it tells of all other mistakes first.
    @raise Refused.Refused for a [hashed] one that is unique, say, or for levels of a sphere that there are not *)

val description : spec -> (string * Bson.t) list
(** As [listIndexes] gives it, and [createIndexes] takes it. *)

val usual_name : Bson.t -> string
(** What a driver calls an index on these keys if nobody has named it: [age_-1_name_1]. *)

val of_description : ?stored:bool -> ?of_series:bool -> Bson.t -> spec

val known : ?told:(spec -> Bson.t) -> ?filter:(Bson.t -> Bson.t) -> spec -> spec list -> bool
(** Whether this very index is among them, or the one that every collection has on its [_id].
    @param told how a refusal has them, if not as {!val-told}
    @param filter what a [partialFilterExpression] is compared by, for the same can be said in many ways: itself if nothing is said
    @raise Refused.Refused if another has its name, or its keys *)

val told : spec -> Bson.t
(** As a refusal has it: the {!description}, but with what is said of the index in another order. *)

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

val has_path : ?collation:Collation.t -> string -> spec -> bool
(** Whether it is an index on [$**] that leads from this path to the documents by all values that {!Wildcard.is_found} lets through. *)

(** {2 What an index has for a document} *)

val key : spec -> Bson.t list -> string
(** That of an entry with these values, one for each field: as {!Key_codec.encode} has them one behind the other, turned around where a
    field goes down. If they are fewer it is what all keys begin with that have them. *)

type entries = {
  keys : string list;  (** distinct, in order; none for a document that the index says nothing of *)
  arrays : int list;
      (** {!Path.arrays} of each field, or nothing if there are none. Of an array the index knows the elements and not the whole. *)
  paths : (string * int) list;  (** what is to be noted of paths instead, if the index is one on [$**], see {!Wildcard.note} *)
}

val entries : ?whole:int -> spec -> Bson.t -> entries
(** @param whole a key that has so many bytes is going to lose its end, which is noted of its path
    @raise Refused.Refused for two arrays side by side, which no index can hold *)

val rows : spec -> Bson.t -> Bson.t list list
(** The values of each entry, in the order of the fields. For an index on [$**] or {!on_path} the path is one of them. *)

val change : ?whole:int -> spec -> Bson.t option -> Bson.t option -> entries * entries
(** Those of a document as it was and as it is, but for some that are the same in both. *)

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
(** The paths in a document that its entries depend on, see {!Expr.paths}; [None] if that is all of it. *)

val text_document : spec -> Text_index.t -> id:string -> Bson.t -> Text_index.document option
(** What a text index is given of one, if it speaks of it.
    @raise Refused.Refused for an array in an ordinary field, and as {!Text_index.type-t.size} *)

val text_change : spec -> Text_index.t -> id:string -> ?before:Bson.t -> ?after:Bson.t -> unit -> Text_index.document option option
(** What it has to have of a document from now on, if that is something else than before. *)

(** {2 One path of an index on [$**]}

    To who looks for something at a path, such an index is one of its own: that of all documents that have this path. A mongod shows it so:
    [{ $_path: 1, "a.b": 1 }]. The planner makes these, and nobody else knows of them. *)

val on_path : spec -> known:(string -> int) -> view -> (spec * int list * bool) option
(** The same with a field for the path before that of the value, {!Path.arrays} of each field, and whether some keys have lost their end. [known] is what
    was noted of a path. [None] if {!Wildcard.val-place} finds none. *)

val part : spec -> part option
val declared : spec -> spec
(** The index of which it is a part, or itself. *)

val note : string -> string
(** Where an index keeps what it has noted of a path: a key of its own among its entries, before all of them. *)

val first_key : string
(** No entry comes before this, and every note does. *)

val path_name : string
(** The name of that field, [$_path]. Its values are paths, for which no collation counts. *)

val beginning : spec -> int -> Bson.t -> string
(** What the key of a document begins with: its values in the first fields, so many, if there are no arrays. *)

val touches : Bson.t -> Bson.t -> spec -> bool
(** Whether an update from one to the other is one for this index: of what it looks at, of the order of these fields, or of the [_id]. Says yes when in
    doubt. To be given both documents once, and then each index. *)
