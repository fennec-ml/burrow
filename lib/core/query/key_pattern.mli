(** What the keys of an index can be: its fields, and behind each of them a direction or the name of another kind of index. *)

type kind = Ordered | Hashed | Sphere | Plane | Wildcard | Text | Columns

val fields : Bson.t -> (string * Bson.t) list
(** @raise Refused.Refused if that is no object *)

val check : projected:bool -> (string * Bson.t) list -> unit
(** @param projected whether a [wildcardProjection] is given with them
    @raise Refused.Refused with the first mistake that a mongod finds *)

val kind : string * Bson.t -> kind
(** That of one field, of keys that {!check} has let through. *)

val is_wildcard : string * Bson.t -> bool
(** Whether the name of a field ends with [$**]. *)
