(** [aggregate]. *)

val fields : (string * Fields.kind) list

val databases : Ask.t -> string list
(** What the pipeline is about: its database, or ["*"]. *)

val writes : Ask.t -> bool
(** Whether it ends with [$out] or [$merge]. *)

val aggregate : Ask.t -> Answer.t
