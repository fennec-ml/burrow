(** The documents of an index that a search is about. *)

type query = {
  fields : Fields.t;
  search : Search.t;
  prefix : string;  (** what every word of the index begins with that counts here *)
  document : string -> Bson.t option;  (** by its id, for what the index cannot tell *)
}

type found = { id : string; score : float  (** zero if nobody asked for it *) }

val all : Table.t -> query -> scored:bool -> found Seq.t
(** In the order in which they came. The index is read along with the sequence. *)

val best : Table.t -> query -> found Seq.t
(** The best first. *)

val count : Table.t -> query -> int
