(** The [let] of a command: values that its selectors and expressions find under [$$name].

    {[
      Variables.of_let Query.Vars.none (Bson.doc [ ("least", Bson.int 5) ])
    ]} *)

val check : string -> unit
(** Whether it can be a name.
    @raise Query.Refused.Refused *)

val of_let : Query.Vars.t -> Bson.t -> Query.Vars.t
(** Behind those that there are. Each can use those before it, and texts are compared by the collation.
    @raise Query.Refused.Refused for a name that is none (9), and for one that asks for a document, which there is not (4890500) *)
