(** What a collection demands of its documents, with the options that MongoDB has for it.

    {[
      Engine.set_validation db people (Validation.make (Bson.doc [ ("age", Bson.doc [ ("$gte", Bson.int 18) ]) ]))
    ]} *)

type t

type level =
  | Off
  | Moderate  (** what did not match before may stay so *)
  | Strict

val make : ?level:level -> Bson.t -> t option
(** By default strict. An empty selector demands nothing. *)

val of_options : Bson.t -> t option
(** From [{validator, validationLevel, validationAction}]. With the action [warn] every document is taken. *)

val options : t -> Bson.t
(** As {!of_options} takes them, those that were given. *)

val rule : t -> Bson.t option

val takes : t -> ?before:Bson.t -> Bson.t -> bool
(** Whether a document may be written.
    @param before what it was, if it is not new *)
