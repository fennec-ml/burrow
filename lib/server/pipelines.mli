(** [aggregate]. *)

val fields : (string * Fields.kind) list

val writes : Ask.t -> bool
(** Whether it ends with [$out] or [$merge]. *)

val aggregate : Ask.t -> Answer.t
