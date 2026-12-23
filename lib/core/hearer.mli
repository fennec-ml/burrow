(** Someone who is told of events, one after another. They are kept until somebody is ready for them: whoever first has to
    read how things are misses nothing of what happens meanwhile.

    {[
      let hearer = Hearer.create print_endline in
      let stock = count () in
      Hearer.tell hearer "one was sold";
      print_int stock;
      Hearer.ready hearer (* prints "one was sold", and from now on everything at once *)
    ]} *)

type 'e t

val create : ('e -> unit) -> 'e t
(** Not ready. The function is {!contained}. *)

val contained : ('a -> unit) -> 'a -> unit
(** What it raises is dropped, whatever it is, for that is not the fault of who tells, nor of the others who are told. *)

val tell : 'e t -> 'e -> unit
(** By one fiber at a time. *)

val ready : 'e t -> unit
(** Tells of all that was kept, and of what comes while it does so. *)

val leave : 'e t -> unit
(** An event that is on its way in another fiber may still come. *)
