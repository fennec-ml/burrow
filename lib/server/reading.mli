(** [find], [count] and [distinct], and what they can say. *)

val shared : (string * Fields.kind) list
(** What all that look for documents have. *)

val find_fields : (string * Fields.kind) list
val find : Ask.t -> Answer.t
val count_fields : (string * Fields.kind) list
val count : Ask.t -> Answer.t

val all_of : Ask.t -> int
(** How many a [count] is about. *)

val distinct_fields : (string * Fields.kind) list
val distinct : Ask.t -> Answer.t
