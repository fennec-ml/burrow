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

val collated : Query.Collation.t option -> t -> t
(** As it is in a collection whose texts are compared so. *)

val options : t -> Bson.t
(** As {!of_options} takes them, those that were given. *)

val all : t option -> Bson.t
(** All three, with MongoDB's usual ones for those that were not given. *)

val changed : t option -> Bson.t -> t option
(** With those that are given in the place of the former ones. From then on none goes without saying. *)

val rule : t -> Bson.t option

val takes : t -> ?before:Bson.t -> Bson.t -> bool
(** Whether a document may be written.
    @param before what it was, if it is not new *)
