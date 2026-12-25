(** What selectors and schemas say of a value: its type, and tests of it.

    {[
      Query.Schema.type_name (Bson.str "Ada") = "string" && Query.Schema.type_codes (Bson.str "number") = [ 1; 16; 18; 19 ]
    ]} *)

val types : (string * int) list
(** The names of the types and their numbers. *)

val type_codes : Bson.t -> int list
(** What [$type] takes: a name, a number, or an array of them. *)

val type_code : Bson.t -> int
val type_name : Bson.t -> string

val pattern : (string -> Pattern.t) -> string -> Pattern.t
(** What {!Pattern.compile} makes of it, or another one that is given, in a selector, which has another number for a null byte. *)

val natural : ?code:int -> string -> Bson.t -> int64
(** The operand of [name] as a whole number that is not negative, of whatever kind. [code] is the number of the refusal: 9. *)

type test = Bson.t -> bool

val anything : test

val all : test list -> test
(** Whether a value passes all of these tests. *)
