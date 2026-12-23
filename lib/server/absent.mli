(** What MongoDB has and Burrow has not: shards, connections to other members, filters for the planner. Tools look whether there is
    any of it, and these commands answer as a MongoDB does that has none. *)

val shards : Ask.t -> Answer.t
(** [shardingState] *)

val no_shards : Ask.t -> Answer.t
(** What only a cluster can do.
    @raise Query.Refused.Refused (203) *)

val connections : Ask.t -> Answer.t
(** [connPoolStats]: those from here to other servers. *)

val locks : Ask.t -> Answer.t
(** [lockInfo]: a write waits for its turn, and holds nothing that another one could ask for. *)

val filters : Ask.t -> Answer.t
(** [planCacheListFilters] *)

val features : Ask.t -> Answer.t
