(** What MongoDB refuses, Burrow refuses, in every kind of database and with MongoDB's number for it.

    {[
      match Minimongo.insert users user with
      | id -> Ok id
      | exception Query.Refused.Refused (11000, _) -> Error "There is an account with this address."
      | exception Query.Refused.Refused (_, why) -> Error why
    ]} *)

exception Refused of int * string
(** The number, and why, in the words of a MongoDB server. *)

val refuse : int -> ('a, unit, string, 'b) format4 -> 'a

val unlinked : int -> string -> string -> 'a
(** What is in another library, which the program has not asked for: what that is, and the library, as ["text"] for [burrow.text]. *)

val duplicate : index:string -> keys:Bson.t -> (string * Bson.t) list -> 'a
(** 11000: another document has this key already, which is these fields. The [keys] are those of the index, as [{email: 1}]. *)

val invalid : Bson.t -> 'a
(** 121: the collection's validator does not take this document. *)

val duplicate_key : int
val failed_validation : int
