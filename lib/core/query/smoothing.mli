(** A mean in which each number counts less the longer ago it came, as MongoDB makes it: in decimals of 34 digits, whatever the numbers are.

    {[
      let mean = Query.Smoothing.make ~alpha:(Option.get (Decimal.of_string "0.5")) in
      List.map (Query.Smoothing.add mean) [ Bson.Float 1.; Float 2.; Int 4 ] = Bson.[ Float 1.; Float 1.5; Float 2.75 ]
    ]} *)

type t

val make : alpha:Decimal.t -> t
(** @param alpha how much the last number counts, between 0 and 1 *)

val add : t -> Bson.t -> Bson.t
(** This number comes, and that is the mean now: a double, or a decimal as soon as one has come. *)
