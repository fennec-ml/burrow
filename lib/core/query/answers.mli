(** What has been found, by all that it depends on: who asks the same again need not look again. *)

type t

val make : keeps:bool -> t
(** Nothing is kept if the same question can have different answers. *)

val find : t -> Bson.t -> Bson.t list option
(** What was found for the same question, as {!Bson.same} has it, unless another one has taken its place since. *)

val or_ask : t -> Bson.t -> (unit -> Bson.t list) -> Bson.t list
(** That, or what is found now. There are 256 places at first, 16384 after many questions, and never more than 32 MB in them. *)
