(** [_mergeAuthzCollections], by which mongorestore brings back users and roles: it restores them into collections of their own
    first, and has them put in their place then. *)

val fields : (string * Fields.kind) list
val run : Ask.t -> Answer.t
