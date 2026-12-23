(** The indexes of a collection in memory. {!add} is what leads to {!Query.Plan} and all that it takes: the rest is reached through
    the functions in here, so that a program for the browser that makes no index does not carry it. *)

type index

(** The documents where a query has to look, by their places in the order of insertion. *)
type found = {
  places : int Seq.t option;  (** each once; [None] for all of the collection, which are as they were inserted *)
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
  find : ids:Entries.t -> doc:(int -> Bson.t) -> Query.Matcher.t -> Query.Sorter.t -> wanted:int -> found;
      (** [ids] has the places by the [_id], and [doc] what is there. *)
}

val specs : t -> Query.Key.spec list
(** The latest first. *)

val add : t option -> Query.Key.spec -> (int * Bson.t) Seq.t -> t
(** Another one, for the documents of the collection with their places.
    @raise Query.Refused.Refused as [move] *)

val drop : t -> string -> t option
