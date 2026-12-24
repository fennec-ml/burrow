(** What there is once in a process. One that was forked has all that its parent had in its memory, but none of the threads that were at it: a lock that one of
    them had closed stays closed there, and what it was about to do is never done. *)

val forks : unit -> int
(** How often this process, or one that it comes from, was forked. *)

val once : (unit -> 'a) -> unit -> 'a
(** What this makes, the same each time, but made anew in a process that was forked. *)
