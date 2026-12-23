(** Grouping where the documents lie. *)

type t

type by =
  | Fields of Query.Grouping.t  (** a [$group]: its documents *)
  | Values of Query.Path.t  (** a [distinct]: each value at the path, once *)

val create : ?collation:Query.Collation.t -> ?passing:bool -> by -> t
(** Texts that are the same to [collation] are one group, which shows the first of them. [passing] is for documents that are gone when the
    next ones come, as {!Columns.documents} are. *)

val close : t -> unit

val add : ?times:int -> t -> Raw.t list -> bool
(** @param times for how many documents each of these stands, whose number is all that a {!Query.Grouping.Count} wants of them
    @return [false] if one of them has what only OCaml knows, like a decimal, or with a collation a letter that is not an English one. Then all has
    to begin again there. *)

val result : t -> Bson.t Seq.t
(** In the order in which they were found. Once, and before the transaction is over. *)
