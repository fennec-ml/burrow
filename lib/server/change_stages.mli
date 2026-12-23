(** The stages after [$changeStream]: each makes one event of one, or leaves it out.

    {[
      let stages = Change_stages.compile [ Bson.doc [ ("$match", Bson.doc [ ("operationType", Bson.str "insert") ]) ] ] in
      Change_stages.run stages ~token event
    ]} *)

type t

val compile : ?vars:Query.Expr.vars -> Bson.t list -> t
(** @raise Query.Refused.Refused also for a stage that may not stand there *)

val selector : t -> Query.Matcher.t
(** What the first of them asks of an event as it comes: those that do not match leave nothing. *)

val split : t -> bool
(** Whether the last one is [$changeStreamSplitLargeEvent]. *)

val of_each_event : t -> Bson.t list
(** The others, as they were given. *)

val run : t -> token:Bson.t -> Answer.t -> Answer.t option
(** What they make of an event, if they let it through.
    @param token that of the event, with which it has to come out: without it nobody could go on behind it
    @raise Query.Refused.Refused (280) if it does not *)
