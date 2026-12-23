(** What came of all commands of a server since it began, as the [metrics] and the [opLatencies] of [serverStatus] tell it.

    {[
      Metrics.looked metrics ~tailable:false (Seen.efforts seen);
      Metrics.answered metrics (Some "find") answer ~seconds:0.002;
      Metrics.latencies metrics (* { reads: { latency: 2000, ops: 1 }, … } *)
    ]}

    After each command a few numbers are added up, in the one domain that serves all connections. *)

open Burrow

type t

val none : unit -> t

type sort = Reads | Writes | Others

val sort_of : string -> sort
(** Of a command, for the sums of the latencies. *)

val answered : t -> string option -> Answer.t -> seconds:float -> unit
(** A command with this name; without one, as Burrow has no such command. For a client can make up names, and is not to fill
    the memory with them. *)

val looked : t -> tailable:bool -> Effort.t list -> unit
(** What it read for that. *)

val went_on : t -> Effort.t list -> unit
(** What a [getMore] read of what was begun before. *)

(** {2 Transactions} *)

val begun : t -> unit
val committed : t -> since:float -> unit
val aborted : t -> since:float -> unit

val transactions : t -> open_:int -> active:int -> Bson.t
(** @param open_ how many there are now
    @param active in how many of them a statement is being done *)

(** {2 To be shown} *)

val asserts : t -> Bson.t
(** How much was refused. *)

val latencies : t -> Bson.t

val bson : t -> commands:string list -> cursors:Bson.t -> expired:Bson.t -> Bson.t
(** @param commands all that there are, for those that nobody has used yet are told as well *)
