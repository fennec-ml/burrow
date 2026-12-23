(** What a collection demands of its documents, with the options that MongoDB has for it.

    {[
      Engine.set_validation db people (Validation.make (Bson.doc [ ("age", Bson.doc [ ("$gte", Bson.int 18) ]) ]))
    ]} *)

type t

type level =
  | Off
  | Moderate  (** what did not match before may stay so *)
  | Strict

type action =
  | Error
  | Warn  (** every document is taken *)
  | Error_and_log

val make : ?level:level -> ?action:action -> Bson.t -> t option
(** By default strict, and what does not fit is refused. An empty selector demands nothing. *)

val of_options : Bson.t -> t option
(** From [{validator, validationLevel, validationAction}]. *)

val options : t -> Bson.t
(** As {!of_options} takes them, those that were given. *)

val beside : Kind.t -> t option -> Bson.t
(** All options of a collection: these and those of its kind, in MongoDB's order. *)

val all : t option -> Bson.t
(** All three, with MongoDB's usual ones for those that were not given. *)

val changed : t option -> Bson.t -> t option
(** With those that are given in the place of the former ones. From then on none goes without saying. *)

val rule : t -> Bson.t option

val is_told : t -> bool
(** Whether somebody is to hear of what does not fit: with {!Warn} and {!Error_and_log}. See {!Engine.on_misfit}. *)

val takes_all : t -> bool
(** With {!Warn} and {!Off}. *)

type verdict =
  | Fits
  | Taken  (** though it does not fit *)
  | Not_taken

val judge : t -> ?before:Bson.t -> Bson.t -> verdict
(** Of a document that is to be written.
    @param before what it was, if it is not new *)
