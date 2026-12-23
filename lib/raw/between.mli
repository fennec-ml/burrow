(** What has changed in a table from one state to a later one. Where both lead to the same page of the file all below that is passed
    over, so it takes about as long as there are changes, however large the table is.

    {[
      match Between.open_ ~was ~now table with
      | None -> []
      | Some b -> let some = Between.next b in Between.close b; some
    ]} *)

type t

val open_ : was:Burrow_lmdb.txn -> now:Burrow_lmdb.txn -> Burrow_lmdb.dbi -> t option
(** Of two transactions that read. [None] if nothing has changed. To be closed before they end. *)

val next : t -> (Raw.t option * Raw.t option) list
(** Some of them, in the order of their keys: what was there, and what is there. At the end there are no more. *)

val close : t -> unit
