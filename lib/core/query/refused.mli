(** What MongoDB refuses, Burrow refuses, in every tier and with MongoDB's number for it. *)

exception Refused of int * string

val refuse : int -> ('a, unit, string, 'b) format4 -> 'a

val unlinked : int -> string -> string -> 'a
(** What is in another library, which the program has not asked for: what that is, and what to call for it. *)

val duplicate : index:string -> (string * Bson.t) list -> 'a
(** 11000: another document has this key already, which is these fields. *)

val invalid : Bson.t -> 'a
(** 121: the collection's validator does not take this document. *)

val duplicate_key : int
val failed_validation : int
