(** Threads that help where one alone would take long: as soon as a calculation has gone on for a moment they share it out among them. What comes of it is the
    same with any number of them, to the last digit.

    {[
      let () = Helpers.use 3
    ]}

    They are not domains and touch nothing of OCaml, so nobody waits for them, and a process that has them can be forked. They come when there is something to
    do, and are gone some seconds after the last of it. *)

val use : int -> unit
(** So many at most, for all calculations together, and none with 0. Unless this is called there are as many as this process may use processors, but for one:
    {!Burrow_system.processors}. *)

val most : unit -> int
(** How many that is. *)
