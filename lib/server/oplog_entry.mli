(** What the log holds in the form that MongoDB has for it in [local.oplog.rs].

    {[
      Oplog_entry.documents ~db:"shop" ~of_:2 [ inserted; changed ]
      (* {op: "c", ns: "admin.$cmd", o: {applyOps: [ {op: "i", ns: "shop.orders", ...}, {op: "u", ...} ] }, ts: ..., t: 1, v: 2, wall: ...} *)
    ]} *)

open Burrow

val documents : db:string -> of_:int -> Oplog.entry list -> Bson.t list
(** Of entries that follow each other in one transaction of this database. What was done to several documents is one entry of MongoDB's,
    and a change of the catalog is one for itself. Each has another time, since a reader that was interrupted goes on behind the last
    that it has seen: the last of the transaction has its time, and those before it are as many nanoseconds earlier as there are entries
    behind them.
    Of the database [local] only the configuration of the replica set is told, and only that there is one.
    @param of_ how many the transaction has in all *)
