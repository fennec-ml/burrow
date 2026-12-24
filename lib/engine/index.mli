(** The entries of an index, and the bytes they are looked up by: those of {!Query.Key}, but no longer than LMDB takes them. *)

val longest : int
(** The bytes of an encoded key that an index keeps; {!shorten} makes a longer one fit. *)

val id : ?collation:Query.Collation.t -> Bson.t -> string
(** The key of a document in the table of its collection, whose [collation] this is. Any value has one, also those that no document can have as its [_id]:
    there is nothing then. *)

val longest_id : int
val hash : int
(** The last bytes of what was cut. *)

val id_is_cut : string -> bool

val shorten : string -> string
(** Itself, if it is no longer than {!longest}. *)

type entries = {
  keys : string list;  (** sorted; to be followed by the id *)
  arrays : int list;
  paths : (string * int) list;  (** see {!Query.Key.entries} *)
  cut : bool;  (** whether some have lost their end, if that is not said of their paths *)
}

val nothing : entries

val join : int list -> int list -> int list
(** The [arrays] of two documents together. *)

val entries : Query.Key.spec -> Bson.t -> entries

val beside : Query.Key.spec -> Beside.ids -> id:string -> entries -> Bson.t -> string
(** What stands beside each of these keys of the document, which are followed by this id. *)

val change : Query.Key.spec -> Bson.t option -> Bson.t option -> entries * entries
(** Those of a document as it was and as it is, see {!Query.Key.change}. *)

val whole : 'i Query.Plan.source -> int
(** Of a key as it is here, the bytes that are the values themselves for sure. *)

val fit : 'i Query.Plan.scan -> 'i Query.Plan.scan
(** Itself, unless it looks for something longer. Then it finds what begins alike too, in the same direction, but in no order. *)

val fitting : 'i Query.Plan.t -> 'i Query.Plan.t
(** The same with these scans. *)
