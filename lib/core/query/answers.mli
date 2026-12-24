(** What has been found, by all that it depends on: who asks the same again need not look again. *)

type t

type question
(** With its hash: that takes longer than to find what is kept for it, so it is made once and not each time that it is asked. *)

val question : Bson.t -> question

val make : keeps:bool -> t
(** Nothing is kept if the same question can have different answers. *)

val find : t -> question -> Bson.t list option
(** What was found for the same question, as {!Bson.same} has it, unless another one has taken its place since. *)

val or_ask : t -> question -> (unit -> Bson.t list) -> Bson.t list
(** That, or what is found now. There are 256 places at first, 16384 after many questions, and never more than 32 MB in them. *)
