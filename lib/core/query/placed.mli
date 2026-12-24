(** What an index of places has for a document: each of its places as the {!Cell} that it is in, or the few that it covers,
    beside each value of the other fields.

    {[
      Query.Placed.tuples Query.Cell.sphere [ (Query.Path.parse "category", false); (Query.Path.parse "place", true) ] shop
      = [ [ String "bakery"; Int64 (* a cell *) 2336903210413395968L ] ]
    ]} *)

val tuples : Cell.frame -> (Path.t * bool) list -> Bson.t -> Bson.t list list
(** A value for each path; with [true] it leads to places, and that is the number of a cell, or null where there is none. Nothing
    for a document without any place.
    @raise Refused.Refused with MongoDB's numbers for a value that is no place *)

val given : Path.t -> Bson.t -> Bson.t list
(** What there is at the end of a path to a place on the earth, whatever it is. *)

val encode : Bson.t -> string
(** The number of a cell as its key. *)

val arrays : Cell.frame -> (Path.t * bool) list -> Bson.t list list -> Bson.t -> int list
(** Of a document and its tuples, as {!Key.val-entries} says it. The last bit of a path to places says that there are several, or one
    that is no point or none for a selector: without it, a document has one entry, which is the place itself. *)
