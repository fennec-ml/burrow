(** What large questions leave behind. OCaml collects while something is allocated, and so a server that nobody asks any more would sit on gigabytes that
    are nobody's, and the system would write them to its swap.

    {[
      let sweeping = Sweeping.make ~sw and running = Running.start () in
      ignore (Running.work running answer);
      Sweeping.left sweeping (Running.grown running)
    ]} *)

type t

val make : sw:Eio.Switch.t -> t

val left : t -> int -> unit
(** So many bytes are not needed any more. Once these are 64 MB, and a quarter of all that there is, they are collected when nobody has asked for anything for a
    tenth of a second: a little at a time, so that who begins to ask again waits for a fraction of a millisecond. *)
