(** Where a change stream goes on, as a client keeps it.

    {[
      Resume_token.(of_bson (to_bson { time; after_end = false; places = [] }))
      (* {_data: "826B2B2DF40000000300"} *)
    ]}

    It begins as MongoDB's do, with the time of the event, which some programs read out of it; and as there, a later one is
    the greater text. *)

type t = {
  time : Burrow.Clock.time;
  after_end : bool;  (** that of an [invalidate], behind which only a new stream can go on *)
  places : (string * Burrow.Clock.time) list;  (** of a stream over all databases, how far it is in each *)
}

val to_bson : t -> Bson.t

val of_bson : Bson.t -> t
(** One of a real mongod is taken by its time.
    @raise Query.Refused.Refused *)
