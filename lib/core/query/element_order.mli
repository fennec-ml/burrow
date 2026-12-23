(** The order in which [$sortArray], [$topN] and their like put the elements of an array: [1] and [-1] go by the elements
    themselves, [{age: -1, name: 1}] by fields of theirs.

    Values are compared whole here: unlike a [$sort] of documents, this looks for nothing in an array but the element that a
    path has the number of.

    {[
      let youngest_first = Query.Element_order.compile (Bson.doc [ ("age", Bson.int 1) ]) in
      Query.Element_order.sort youngest_first people
    ]} *)

type t

val compile : ?collation:Collation.t -> Bson.t -> t
(** @raise Refused.Refused with 2942505, 2942506 or 2942507 for what is no order *)

val reverse : t -> t

val sort : t -> Bson.t list -> Bson.t list
(** Stable. *)
