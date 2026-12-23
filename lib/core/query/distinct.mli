(** What [distinct] answers.

    {[
      Query.Distinct.values (Query.Path.parse "tags") (List.to_seq posts)
    ]} *)

val values : Path.t -> Bson.t Seq.t -> Bson.t list
(** The values at the path, in order. An array gives its elements, and of equal values it is the first one: 1 and not 1.0. *)
