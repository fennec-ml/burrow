(** Whose time it is. Long work in here and in {!Burrow_core} calls {!Query.Pace.now} now and then; this says what is to happen then,
    and in whose name: that of the command which a fiber is doing.

    {[
      let started = Unix.gettimeofday () in
      let step () = if Unix.gettimeofday () -. started > 5. then failwith "it takes too long" else Eio.Fiber.yield () in
      Turns.taking step (fun () -> Engine.count db people selector)
    ]}

    One fiber often does what others asked for: it writes for all that wait for the writer, and it tells observers of what was
    committed. That takes nothing of the time that it has itself, and when it is ended the others are not. *)

val taking : (unit -> unit) -> (unit -> 'a) -> 'a
(** Work in this fiber, and in those that it forks meanwhile, calls the first function. *)

val alone : (unit -> 'a) -> 'a
(** Work that belongs to nobody: it is done to its end. *)

val lent : ('a -> 'b) -> 'a -> 'b
(** A function that another fiber will run, but in the name of this one. *)
