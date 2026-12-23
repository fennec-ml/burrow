(** Grouping where the documents lie. *)

type t

type by =
  | Fields of Query.Grouping.t  (** a [$group]: its documents *)
  | Values of Query.Path.t  (** a [distinct]: each value at the path, once *)

val create : ?passing:bool -> by -> t
(** [passing] is for documents that are gone when the next ones come, as {!Columns.documents} are. *)

val close : t -> unit

val add : t -> Raw.t list -> bool
(** [false] if one of them has what only OCaml knows, like a decimal. Then all has to begin again there. *)

val result : t -> Bson.t Seq.t
(** In the order in which they were found. Once, and before the transaction is over. *)
