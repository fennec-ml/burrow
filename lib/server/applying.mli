(** [applyOps]: entries of a log, as {!Oplog_entry} has them, are done again. So [mongorestore --oplogReplay] takes a dump forward to the
    moment at which it ended.

    {[
      Client.run client ~db:"admin" [ ("applyOps", Array [ Bson.doc [ ("op", Bson.str "i"); ("ns", Bson.str "shop.orders"); ("o", order) ] ]) ]
    ]}

    Each is done by itself, and one that has been done before changes nothing. *)

val databases : Ask.t -> string list
(** Which the entries are about. *)

val run : Ask.t -> Answer.t
(** Ends at the first that is refused. Who asks has to be allowed what the entries do before one of them is done. *)
