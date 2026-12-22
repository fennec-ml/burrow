(** A copy of a database that follows its log: another machine's, or a directory beside it.

    Begin with a {!Engine.backup}, opened as a database, and call {!step} again and again. *)

type t

val create : Engine.t -> t
val last_applied : t -> int64

val step : t -> pull:(from_lsn:int64 -> Oplog.entry list) -> int
(** Applies what [pull] has, which is {!Engine.oplog_tail} of the source or the same over the network, and says how many
    entries that were. *)

val lag : t -> source_lsn:int64 -> int64

val too_stale : t -> source_floor:int64 -> bool
(** The source has dropped entries that are missing here: only a new backup helps. *)
