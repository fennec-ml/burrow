(** A stable sort for values that are dear to compare.

    A number made of each decides most comparisons. Only where two have the same are the values themselves looked at.

    {[
      Merge_sort.by ~prefix:Bson.prefix Bson.compare [| Int 3; String "a"; Int 1 |] = [| Int 1; Int 3; String "a" |]
    ]} *)

val by : prefix:('a -> int) -> ('a -> 'a -> int) -> 'a array -> 'a array
(** [prefix] has to be in the order of the comparison: what has a smaller one comes first. *)
