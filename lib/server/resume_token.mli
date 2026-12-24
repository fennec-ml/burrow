(** Where a change stream goes on, as a client keeps it.

    {[
      Resume_token.(to_bson { time; event = Some { index = 0; uuid; ends = false; fragment = None } })
      (* {_data: "826B2B2F530AF1C2002B042C0100296E5A1004D7FEE6ACECF84DC3B213351C68E95ADF04"} *)
    ]}

    They are MongoDB's own, so programs that read the time or the collection out of one can do so, and of two the later one is the
    greater text. What MongoDB puts behind that, the kind of the event and the key of the document, says nothing more here, for the time and
    the index are enough to find an event. *)

type event = {
  index : int;  (** which entry of its transaction it is from, in all databases together *)
  uuid : string;  (** of its collection, or empty *)
  ends : bool;  (** it is the [invalidate] after that, behind which only a new stream can go on *)
  fragment : int option;  (** which part of an event that was too large, from 0 *)
}

type t = {
  time : Burrow.Clock.time;
  event : event option;  (** that was the last one; without it, everything before this time has been told, and nothing of it *)
}

val of_entry : ?fragment:int -> Burrow.Oplog.entry -> ends:bool -> t
(** Behind an event of this entry. *)

val to_bson : t -> Bson.t

val of_bson : Bson.t -> t
(** Also one of a real mongod.
    @raise Query.Refused.Refused *)
