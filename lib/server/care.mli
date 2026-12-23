(** Looking after what is stored: whether it is as it should be, and what can be done if not.

    {[
      (* { validate: "orders", repair: true } *)
      Care.validate ask (* { valid: true, repaired: true, …, nrecords: 1200, nIndexes: 2, keysPerIndex: { … }, … } *)
    ]} *)

val repairs : Ask.t -> bool
(** Whether a [validate] may write. *)

val validate : Ask.t -> Answer.t
(** Reads the collection, and looks for the entries of each document in all of its indexes; with [metadata] it reads nothing.
    With [repair] or [fixMultikey] an index that is wrong is built anew. The documents themselves are never touched. *)

val reindex : Ask.t -> Answer.t
(** Builds all indexes of a collection anew. *)

val compact_fields : (string * Fields.kind) list

val compact : Ask.t -> Answer.t
(** There is nothing to do: what is freed is written to again. *)

val plan_fields : (string * Fields.kind) list

val forget_plans : Ask.t -> Answer.t
(** [planCacheClear]: a plan is made for each query, and none is kept. *)

val sync_fields : (string * Fields.kind) list

val sync : Ask.t -> Answer.t
(** [fsync] waits until all that was written is on the disk, and with [lock] nothing more is written then, see {!Frozen}. *)

val unlock : Ask.t -> Answer.t
(** [fsyncUnlock] *)
