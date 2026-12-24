(** What has changed in a table from one state to a later one. Where both lead to the same page of the file all below that is passed
    over, so it takes about as long as there are changes, however large the table is.

    {[
      match Between.open_ ~was:(was, Some table) ~now:(now, Some table) with
      | None -> []
      | Some changes -> Between.next changes
    ]} *)

type t

type side = Burrow_lmdb.txn * Burrow_lmdb.dbi option
(** One that reads, and the table, which can be another one than on the other side, or none *)

val open_ : was:side -> now:side -> t option
(** [None] if nothing has changed. It is of no use any more when one of the two transactions has ended. *)

val next : t -> (Raw.t option * Raw.t option) list
(** Some of them, in the order of their keys: what was there, and what is there. At the end there are no more.
    @raise Burrow_lmdb.Damaged at the end, after all the others, if there is something that cannot be read. It counts as not there. *)
