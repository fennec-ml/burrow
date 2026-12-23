(** Records what is done in a database in its [system.profile], if it is asked to with [{profile: 1}] (what is slow) or [{profile: 2}]
    (everything), and tells the one who opened the endpoint of commands that are slow, see {!Event.Slow}.

    {v
      > db.setProfilingLevel(2)
      > db.orders.find({ paid: false })
      > db.system.profile.find({ op: "query" })
      { op: "query", ns: "shop.orders", command: { find: "orders", … }, planSummary: "COLLSCAN", docsExamined: 1200, … }
    v}

    As long as nobody profiles and nothing is slow, it takes a look at the clock for each command. *)

val fields : (string * Fields.kind) list

val run : Ask.t -> Answer.t
(** The command [profile]. *)

val sets_level : Ask.t -> bool
(** Whether this command has something recorded from now on, for which a collection is needed. *)

val is_on : Server.t -> bool
(** Whether something may be recorded, in one database or another. *)

val note : Ask.t -> about:(Ask.t -> string list) -> (Answer.t, Answer.error) result -> unit
(** A command is done, which was [about] these databases. *)

val settle : Ask.t -> unit
(** Before a command: if it is about [system.profile], what was recorded until now is there afterwards. *)
