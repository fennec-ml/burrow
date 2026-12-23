(** What [distinct] answers.

    {[
      Query.Distinct.(values (path "tags") (List.to_seq posts))
    ]} *)

val path : string -> Path.t
(** What it makes of its key: any number in it, [01] too, is for an array the number of an element, and never a name. *)

val values : ?collation:Collation.t -> Path.t -> Bson.t Seq.t -> Bson.t list
(** The values at the path, in order. An array gives its elements, and of equal values it is the first one: 1 and not 1.0. *)
