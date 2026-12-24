(** The logs of all databases as the one that the members of a replica set of MongoDB have in [local.oplog.rs]. Older programs follow it,
    where newer ones open change streams.

    {[
      let log = Oplog_reader.open_ databases ~since:Clock.none ~backwards:true in
      Oplog_reader.next log (* the last entry, as {!Oplog_entry} has it *)
    ]}

    It goes back as far as the logs of all databases do, so that nothing is missing in between. *)

open Burrow

type t

val open_ : Databases.t -> since:Clock.time -> backwards:bool -> t
(** @param since what is earlier is left out *)

val next : ?pace:(unit -> unit) -> t -> Bson.t option
(** [None] if there is nothing more. One that does not go backwards can be asked again later.
    @raise Query.Refused.Refused (136) if what comes next is not kept any more *)

val await : t -> seconds:float -> (unit -> 'a option) -> 'a option
(** Looks, and again after each write, until there is something or so much time has passed. *)

val since : Bson.t -> Clock.time
(** What a selector as [{ts: {$gt: Timestamp(...)}}] says, with which every reader goes on: so nobody has to look at all that is before. *)

val size : Databases.t -> Engine.sizes
(** Of all these logs. *)
