(** Looking after what is stored. *)

val validate : Ask.t -> Answer.t
(** Reads the collection and its indexes, or with [metadata] nothing. What it finds is told and not repaired. *)

val compact_fields : (string * Fields.kind) list
val compact : Ask.t -> Answer.t
val sync_fields : (string * Fields.kind) list

val sync : Ask.t -> Answer.t
(** [fsync] *)

val plan_fields : (string * Fields.kind) list
(** Of [planCacheClear], which has nothing to do: a plan is made for each query. *)
