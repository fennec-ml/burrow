(** What this process takes of the machine. *)

type t = { resident : int;  (** bytes of memory *) virtual_ : int;  (** bytes of addresses *) faults : int;  (** pages that had to come from the disk *) }

val now : unit -> t
(** As Linux tells it. Elsewhere it is the memory of OCaml alone, without what is mapped of the databases. *)
