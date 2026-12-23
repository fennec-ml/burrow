(** A text index: which documents have which words. {!Finding} asks it. *)

type document = Query.Text_index.document = {
  id : string;
  prefix : string;  (** which each of its words begins with here *)
  value : Bson.t;
  size : int;  (** of its texts in bytes *)
}

val write : Fields.t -> Table.t -> gone:string list -> come:document list -> unit
(** One that has changed goes and comes. Several at once are much less work than one by one.
    @raise Query.Refused.Refused for a language that there is not, before anything is written *)

val number : Table.t -> string -> int option
(** Of the document with this id, if it is there and has any words. *)

val tidy : Table.t -> bool
(** Once many documents were added: makes one part of all, a piece with each call, until it says that nothing is left to do. *)
