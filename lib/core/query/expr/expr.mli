(** Expressions: what [$project], [$group] and [$expr] compute with.

    {[
      let total = Query.Expr.compile (Bson.doc [ ("$multiply", Bson.array [ Bson.str "$price"; Bson.str "$count" ]) ]) in
      Query.Expr.run total order
    ]}

    Every operator of MongoDB 8 is here, each in the file of its kind, but [$function], which runs JavaScript. [$meta] is refused
    where it asks for what a document does not carry here: the score of a search, the key of a sort, the distance of a place. *)

type t
(** @canonical Burrow_core.Query.Expr.t *)

val at_one_time : Vars.t -> Vars.t
(** For what is read with several expressions: [$$NOW] is the same time in all of them. *)

val compile : ?vars:Vars.t -> ?late:bool -> Bson.t -> t
(** What is constant is computed at once, and what fails there is refused before there is a document.
    @param late everything is left until there is one, as in an update
    @raise Refused.Refused for an operator that does not exist or arguments it does not take *)

val constant : t -> Bson.t option
(** Its value, or {!missing}, if that needs no document. *)

val term : t -> Term.t
(** What it is made of, for {!Formula}. *)

val map : (Term.t -> Term.form) -> (Bson.t -> Bson.t) -> t -> t
(** What a function makes of its value, or of {!missing}, and how that is said to who computes it in another way. If it needs no document it is done at once. *)

val unless_array : t -> (Bson.t -> Bson.t) -> t
(** The same, but where that is an array this says of the document what counts instead. *)

val names : t -> string list option
(** If it is nothing but what is at some place in the document: the names that lead there, and none for all of it. *)

val parts : t -> (string * t) list option
(** The expressions in a document of several. *)

val run : t -> Bson.t -> Bson.t
(** The value for a document, or {!missing}.
    @raise Refused.Refused where MongoDB fails too: a string in [$add], a division by zero. *)

val paths : Bson.t -> string list option
(** What an expression, or a document of several, reads: all that is at these paths, or {!Path.kind_of} one. [None] for the whole document. Of the elements of an
    array it is what is asked of the variable that stands for them: [{$map: {input: "$items", in: "$$this.price"}}] reads [items.price]. *)

val reads : t -> string list option
(** The same of what has been compiled. *)

val fields : Bson.t -> string list option
(** The top-level fields among them. *)

val missing : Bson.t
(** Stands for the absence of a value. Compare with [==]. *)

val truthy : Bson.t -> bool
(** Everything but false, zero, null and {!missing}. *)
