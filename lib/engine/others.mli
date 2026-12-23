(** What other processes write into the same database. Nobody has to look for it again and again: they ring, as long as somebody
    here waits.

    {[
      let others = Others.make ~sw store ~heard:(fun () -> tell_all_who_wait ()) in
      Others.waiting others (fun () -> Eio.Promise.await there_is_more)
    ]} *)

type t

val make : sw:Eio.Switch.t -> Store.t -> heard:(unit -> unit) -> t
(** [heard] is called, one call after the other, when there may be something new. It runs in a fiber of the switch, and where the
    switch is. *)

val listen : t -> unit
(** From now on, until as many have said {!leave}. What another process has written before this has to be looked for after it. *)

val leave : t -> unit

val waiting : t -> (unit -> 'a) -> 'a
(** Between the two. *)

val stop : t -> unit
(** Before the store is closed. *)
