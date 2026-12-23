(** A copy of a database that follows its log: another machine's, or a directory beside it.

    Begin with a {!Engine.backup} of a database that keeps a log, opened as a database, or with an empty one if the log goes back to
    the beginning. Then call {!step} again and again.
    {[
      let copy = Replica.create (Engine.open_ ~sw "/backup/today") in
      Replica.step copy ~pull:(fun ~after -> Option.map fst (Engine.oplog_read source ~after ~upto:(Engine.oplog_saved source ~least:(Engine.oplog_last source)) 1000))
    ]} *)

type t

val create : Engine.t -> t
(** It is one until something else is written into it: to take the place of the other it needs nothing but that. Raises [Invalid_argument]
    for a database with collections and no log: nobody knows how far that is a copy. *)

val last_applied : t -> int
(** The number of the entry in the log of the source. *)

exception Too_stale
(** The source has dropped entries that are missing here: only a new backup helps. *)

val step : t -> pull:(after:int -> Oplog.entry list option) -> int
(** Applies what [pull] has behind this entry, or [None] if that is not there any more, and says how many entries that were.
    @raise Too_stale *)
