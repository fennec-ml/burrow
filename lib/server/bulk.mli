(** [bulkWrite], with which newer drivers send writes into many collections as one command. *)

val fields : (string * Fields.kind) list
val run : Ask.t -> Answer.t

val namespaces : Ask.t -> (string * string) list
(** The databases and collections that it names. *)

val databases : Ask.t -> string list
(** Those it writes into; it is sent to [admin]. *)
