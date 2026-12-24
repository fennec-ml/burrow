(** The time of what is written, as a replica set of MongoDB has it: the seconds, and a number that tells those of one second
    apart. Here that number is the nanoseconds. So the times of several databases are in order without a counter that all of
    them would have to share, also if several processes write.

    {[
      let before = Clock.now () in
      ignore (Engine.insert db c doc);
      Engine.present db > before
    ]} *)

type time = int
(** The seconds since 1970 times 2{^30}, and the number. The later one is the greater one. *)

val none : time
(** Before all others. *)

val make : int -> int -> time
(** Of the seconds and the number, as they are in a [Timestamp]. No number is greater here than 2{^30} - 1. *)

val parts : time -> int * int

val timestamp : time -> Bson.t
val milliseconds : time -> int64
(** Since 1970, as a [Date] has them. *)

val shift : time -> float -> time
(** So many seconds later. *)

val now : unit -> time
(** Whatever this process writes from now on is later. *)

val next : after:time -> time
(** For what is written now: later than [after], and than all that this process has written before. If the clock of the system is
    set back, this one waits for it and counts on meanwhile. *)

val take : int -> after:time -> time
(** So many at once, of which this is the last. *)
