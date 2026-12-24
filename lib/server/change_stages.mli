(** The stages after [$changeStream]: each makes one event of one, or leaves it out.

    {[
      let stages = Change_stages.compile [ Bson.doc [ ("$match", Bson.doc [ ("operationType", Bson.str "insert") ]) ] ] in
      List.filter_map (Change_stages.run stages ~token) (Change_event.of_entry options ~about ~db engine entry)
    ]} *)

type t

val first_of : Bson.t -> string
(** Many stages are short for others, by which MongoDB names them: the first of those. *)

val compile : ?vars:Query.Vars.t -> Bson.t list -> t
(** @raise Query.Refused.Refused also for a stage that may not stand there *)

val selector : t -> Query.Matcher.t
(** What they ask of an event as it comes: those that do not match leave nothing. *)

val can_pass : t -> ?unknown:string list -> Bson.t -> bool
(** Whether an event has all that they ask of it as it comes, as far as that can be said without these fields. *)

val split : t -> bool
(** Whether the last one is [$changeStreamSplitLargeEvent]. *)

val of_each_event : t -> Bson.t list
(** The others, as they were given. *)

val run : t -> token:Bson.t -> Change_event.t -> Answer.t option
(** What they make of an event, if they let it through.
    @param token that of the event, with which it has to come out: without it nobody could go on behind it
    @raise Query.Refused.Refused (280) if it does not, and (47) if the event lacks a document that is required, and it is not left out for
      another reason *)
