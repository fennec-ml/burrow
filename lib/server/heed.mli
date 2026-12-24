(** Who comes across something that a transaction of another client uses waits until that is over, as in MongoDB.

    {[
      Heed.while_used ask [ "people" ];
      Engine.drop_collection engine "people"
    ]} *)

open Burrow

val await : Ask.t -> Engine.holder -> unit
(** Until that transaction is over, or this command has to end. *)

val while_used : Ask.t -> string list -> unit
(** For what changes these collections of the database themselves, or their indexes: waits for the transactions that have read or written in them by
    now. One that comes to them later is refused when it writes there (112). *)

val writing : (Engine.holder -> unit) -> (heeds:bool -> 'a) -> 'a
(** [writing wait f] is for {!Burrow.Engine.together}: does it, and once more whenever it has waited for what was in its way. *)

val most : int
(** After so many times it goes ahead without heeding anybody, so that nobody waits for ever. Then the transaction in its way is refused at its
    commit. *)
