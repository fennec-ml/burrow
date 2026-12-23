(** What [serverStatus] tells: how a server is doing, and what it has done since it began.

    {[
      (* { serverStatus: 1, none: 1, metrics: 1 } *)
      Server_status.run ~commands ask (* { host: "ada:27017", …, uptime: 3600, …, metrics: { … } } *)
    ]}

    It is in sections, and those that are named with 0 are left out; or all of them but those that are named with 1, if there is a
    [none: 1]. What MongoDB tells of parts that are not here, as of its cache or its shards, is left out and not made up. *)

val run : commands:(unit -> string list) -> Ask.t -> Answer.t
(** @param commands the names of all that there are *)

val diagnostic : commands:(unit -> string list) -> Ask.t -> Answer.t
(** [getDiagnosticData]: this and the state of the replica set in one, which exporters ask for. *)
