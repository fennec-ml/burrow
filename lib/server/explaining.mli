(** How a command would be answered: which index it uses, and how much it finds. *)

val fields : (string * Fields.kind) list
val run : fields_of:(string -> Fields.t option) -> Ask.t -> Answer.t
(** @param fields_of what a command can say, if there is one with this name *)

val explain : Ask.t -> Bson.t -> verbosity:string -> Answer.t
(** A command that is not the one that is asked, as [aggregate] with [explain: true]. *)
