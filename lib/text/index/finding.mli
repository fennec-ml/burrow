(** The documents of an index that a search is about. *)

type query = {
  fields : Fields.t;
  search : Search.t;
  prefix : string;  (** what every word of the index begins with that counts here *)
  every : bool;  (** whether all documents are looked for, and no word *)
}

val all : query -> scored:bool -> Query.Text_index.reading
(** In the order in which they came. But where there are phrases the documents come first that have all their words, for most of the others are read in vain. *)

val best : query -> enough:int option -> Query.Text_index.reading
(** The best first. [enough] says how many will do, if every one that is found is taken. *)

val count : query -> Query.Text_index.lookup -> int
