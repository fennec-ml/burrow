(** What a command says, each part of the kind that it has to be.
    All raise {!Query.Refused.Refused} for another type, and leave out what is not there. *)

type t = Bson.t

val document : t -> string -> Bson.t
(** An empty one if it is not there. *)

val document_opt : t -> string -> Bson.t option
val int : t -> string -> int option
val int64 : t -> string -> int64 option
val flag : ?default:bool -> t -> string -> bool
val list : t -> string -> Bson.t list

val text : t -> string -> string
(** This one has to be there. *)

val without_let_and_collation : t -> unit
(** Refuses options that would change the answer, and that Burrow does not have. *)

val whole_number : string -> Bson.t -> int
(** The value of the field with that name. *)

val wrong : string -> Bson.t -> string -> 'a
(** Refuses it, and says which type it should have. *)
