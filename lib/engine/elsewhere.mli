(** Other processors, for what takes long.

    The fibers of a domain share one processor, and a long read has to make room for the others now and then. It can go on in another domain instead, which there is for
    as long as it takes: then it holds up nobody, and several of them run at the same time. {!Engine} begins its reads with {!able}, and whoever gives them their
    [pace] decides when it is time to {!go}:

    {[
      Elsewhere.use 4;
      let began = Unix.gettimeofday () in
      let pace () = if Unix.gettimeofday () -. began > 0.002 && not (Elsewhere.go ()) then Eio.Fiber.yield () in
      Engine.count db ~pace people selector
    ]}

    A program that does not call {!use} has only the domains that it makes itself. *)

val use : int -> unit
(** At most so many at a time. [Unix.fork] is not possible any more once there was one. *)

val able : (unit -> 'a) -> 'a
(** Does it here, and in another domain from the first {!go} on. Whatever it has to wait for it waits for here again, so it can do all that a fiber can. But
    what others may change meanwhile it must not touch.

    If this fiber is cancelled, the work ends with its next {!go}. *)

val go : ?leave:(unit -> unit -> unit) -> unit -> bool
(** Whether it goes on elsewhere from here. [false] if it was not begun with {!able}, or if there are as many already: then make room in another way.

    Whoever counts something that each domain has for itself gives [leave]: it is called there when the work comes back, and what it returns is called here. *)
