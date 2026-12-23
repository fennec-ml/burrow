(** A text index: which documents have which words. {!Finding} asks it. *)

type document = {
  id : string;
  prefix : string;  (** its values of the ordinary fields before the text ones, which each of its words begins with here *)
  value : Bson.t;
}

val add : Fields.t -> Table.t -> document list -> unit
(** Several at once are much less work than one by one.
    @raise Query.Refused.Refused for a language that there is not, before anything is written *)

val remove : Table.t -> string -> unit
(** One, by its id. *)

val tidy : Table.t -> bool
(** Once many documents were added: makes one part of all, a piece with each call, until it says that nothing is left to do. *)
