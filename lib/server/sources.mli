(** What a pipeline can begin with instead of the documents of a collection: [$documents], [$currentOp], [$listSessions],
    [$collStats], [$indexStats]. *)

val of_ : Ask.t -> ?vars:Query.Expr.vars -> string option -> Bson.t list -> (Bson.t Seq.t * Bson.t list) option
(** What the first stage makes, if it is such a one, and the stages that follow.
    @param vars what [let] has given names to
    @raise Query.Refused.Refused if it cannot stand there, with a collection or without *)
