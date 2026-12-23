(** How a command would be answered: which index it uses, and how much it finds and has to look at for that. Nothing is written. *)

val fields : (string * Fields.kind) list
val run : fields_of:(string -> Fields.t option) -> Ask.t -> Answer.t
(** @param fields_of what a command can say, if there is one with this name *)

val pipeline : Ask.t -> Answer.t
(** [aggregate] with [explain: true], which is an older way to ask. *)
