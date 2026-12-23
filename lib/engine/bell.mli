(** Is rung when something has happened, for the fibers that wait for it. To ring one that nobody waits for costs nothing.

    {[
      let more = Bell.make () in
      Eio.Fiber.fork ~sw (fun () -> Queue.add 1 queue; Bell.ring more);
      Bell.wait more ~seconds:1. (fun () -> Queue.take_opt queue)
    ]} *)

type t

val make : ?above:t -> unit -> t
(** @param above is rung with it *)

val ring : t -> unit

val wait : t -> seconds:float -> (unit -> 'a option) -> 'a option
(** What the function finds, which is called now and again whenever the bell was rung. Nothing that happens meanwhile is
    missed. [None] if it has found nothing after so many seconds. *)
