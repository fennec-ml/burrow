val compile : Bson.t -> Bson.t -> bool
(** The test a [$jsonSchema] makes. Keywords and types that MongoDB does not know are refused. *)

val types : (string * int) list
(** The names of the types and their numbers. *)

val type_codes : Bson.t -> int list
(** What [$type] takes: a name, a number, or an array of them. *)

val type_code : Bson.t -> int
val type_name : Bson.t -> string

val pattern : ?options:string -> string -> Pattern.t
(** {!Pattern.compile} for a selector, which has another number for a null byte. *)

val natural : ?code:int -> string -> Bson.t -> int64
(** The operand of [name] as a whole number that is not negative, of whatever kind. [code] is the number of the refusal: 9. *)

val all : (Bson.t -> bool) list -> Bson.t -> bool
(** Whether a value passes all of these tests. *)
