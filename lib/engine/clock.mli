(** The time of what is written, as a replica set of MongoDB counts it: the seconds, and a number that tells those of one
    second apart.

    {[
      let before = Clock.now () in
      ignore (Engine.insert db c doc);
      (Engine.oplog_last db).time > before
    ]}

    One clock goes for all databases of a process, so what is written later has the greater time, wherever it is written. *)

type time = int * int

val now : unit -> time
(** Everything that this process writes from now on has a greater one. *)

val next : after:time -> time
(** For what is written now. It is greater than [after], too, which another process may have given. *)
