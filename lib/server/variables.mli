(** The [let] of a command: values that its selectors and expressions find under [$$name].

    {[
      Variables.of_let (Bson.doc [ ("least", Bson.int 5) ])
    ]} *)

val check : string -> unit
(** Whether it can be a name.
    @raise Query.Refused.Refused *)

val of_let : Bson.t -> Query.Expr.vars
(** Each can use those before it.
    @raise Query.Refused.Refused for a name that is none (9), and for one that asks for a document, which there is not (4890500) *)
