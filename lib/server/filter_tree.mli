(** What of a [partialFilterExpression] no index can go by, as a refusal of MongoDB draws it: a line for each condition, and below it what it is made of.

    {[
      Filter_tree.refused (Bson.doc [ ("a", Bson.doc [ ("$ne", Bson.int 1) ]) ]) (* "$not\n    a $eq 1\n" *)
    ]} *)

open Burrow

val refused : Bson.t -> string
(** The first such condition of a selector that is one; [""] if there is none. *)
