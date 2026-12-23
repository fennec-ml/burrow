(** The indexes of a collection in memory. {!add} is what leads to {!Query.Plan} and all that it takes: the rest is reached through
    the functions in here, so that a program for the browser that makes no index does not carry it. *)

type index

(** Where a query has to look. *)
type found = {
  docs : (int * Bson.t) Seq.t;  (** each once, with its place in the order of insertion *)
  sorted : bool;  (** they come in the order that was asked for, those that are equal in it as they were inserted; otherwise all do *)
  exact : bool;  (** all of them match *)
  count : unit -> int;  (** if they are [exact], how many there are *)
  stages : unit -> Bson.t;  (** as [explain] names them *)
}

(** A value that never changes, as {!Entries.t} is one. *)
type t = private {
  all : index list;
  move : at:int -> before:Bson.t option -> after:Bson.t option -> t;
      (** A document was, or is now, at this place.
          @raise Query.Refused.Refused if another has a key of a unique index, or no index can hold it *)
  find :
    collation:Query.Collation.t option -> ids:Entries.t -> docs:Docs.t -> ?scored:bool -> Query.Matcher.t -> Query.Sorter.t -> reading:bool ->
    wanted:int -> found option;
      (** [ids] has the places by the [_id], as [collation] has that, and the rest is as {!Query.Plan.choose} has it. [None] if it is best to
          look at all documents as they were inserted. [scored] documents come with how well they answer the [$text], see {!Query.Scored}. *)
}

val specs : t -> Query.Key.spec list
(** In the order in which they were made. *)

val text : t -> Query.Text_index.t option
(** Of the one that has texts, if there is one. *)

val add : t option -> Query.Key.spec -> (int * Bson.t) Seq.t -> t
(** Another one, for the documents of the collection with their places.
    @raise Query.Refused.Refused as [move] *)

val drop : t -> string -> t option
