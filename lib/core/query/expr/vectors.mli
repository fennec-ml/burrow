(** Vectors: arrays of numbers as compact binary data of subtype 9, and how near two of them are to each other.
    [{$similarityDotProduct: [[1, 2], [3, 4]]}] is 11. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$similarityCosine"]. *)

val subtype : int
(** Of the binary data: 9. *)

val floats : string
(** What that begins with if the numbers in it are floats. *)

val of_list : big_endian:bool -> Bson.t list -> string
(** Bits if all are bools, 0 or 1; else bytes if all are small whole numbers, and else floats.
    @raise Notation.Unfit for anything that is no number for one. *)

val to_list : big_endian:bool -> string -> Bson.t list
(** @raise Refused.Refused for bytes that are no vector *)
