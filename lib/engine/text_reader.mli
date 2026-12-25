(** What a [$text] finds, one document after the other, as somebody wants them.

    {[
      let found = Text_reader.find w records way (Observer.query (Backend.query ~selector ~limit:20 ())) ~others in
      Seq.iter (fun (found : Text_reader.found) -> print_endline (Bson.to_string (Burrow_raw.Raw.decode found.raw))) found
    ]} *)

type rest
(** What comes behind one of them. It holds no transaction. *)

val held : rest -> int
(** The bytes that this takes in memory, more or less. *)

type found = private {
  raw : Raw.t;
  score : float option;  (** if the query asks for it, and it is not another branch of an [$or] that has found the document *)
  behind : rest;
}

val rest : found -> rest option
(** None if it is known that nothing comes behind it. *)

val find :
  _ Catalog.work -> Store.db -> Way.t -> Observer.query -> others:(Query.Matcher.t -> Way.plan -> Raw.t list Seq.t) -> found Seq.t
(** In the order of the query and within its limits. [others] finds what matches a selector without a [$text]. *)

val go_on : _ Catalog.work -> Catalog.collection -> Store.db -> rest -> found Seq.t
(** In another transaction. A document comes as it is then, or not at all if it does not match any more.
    @raise Query.Refused.Refused with 175 if the index is gone *)

val count : _ Catalog.work -> Store.db -> Way.t -> int option
(** How many there are, if the index alone can say it. *)
