(** What a document goes by in an order, as bytes that sort like that. *)

val of_document : Query.Sorter.t -> Bson.t -> string

val of_values : (Bson.t * bool) list -> string
(** One for each field, and whether that one goes down, as {!Burrow_core.Query.Sorter.keys} gives them. *)
