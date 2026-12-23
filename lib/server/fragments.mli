(** The parts of a change event that is too large for one document, as [$changeStreamSplitLargeEvent] makes them.

    {[
      Fragments.of_event event ~id:(fun n -> Resume_token.to_bson { token with event = Some { last with fragment = Some n } })
      (* [{_id: ..., splitEvent: {fragment: 1, of: 2}, wallTime: ..., clusterTime: ..., fullDocument: {...}};
          {_id: ..., splitEvent: {fragment: 2, of: 2}, fullDocumentBeforeChange: {...}}] *)
    ]}

    Each has some of its fields, the small ones first, and whoever puts all of them into one object has the event. *)

val are_needed : Answer.t -> bool

val of_event : id:(int -> Bson.t) -> Answer.t -> Answer.t list
(** @param id the [_id] of each part, from 0
    @raise Query.Refused.Refused (7182500) if a field is too large by itself *)

val check_whole : string -> unit
(** @raise Query.Refused.Refused (10334) if an encoded event is larger than any client can take *)
