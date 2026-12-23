(** Expressions: what [$project], [$group] and [$expr] compute with.

    {[
      let total = Query.Expr.compile (Bson.doc [ ("$multiply", Bson.array [ Bson.str "$price"; Bson.str "$count" ]) ]) in
      Query.Expr.run total order
    ]}

    Everything MongoDB has is here except [$function], [$accumulator] and [$meta]. *)

type t

type vars = (string * Bson.t ref) list
(** Variables from outside, as [$lookup] gives its pipeline. *)

val compile : ?vars:vars -> Bson.t -> t
(** @raise Refused.Refused for an operator that does not exist or arguments it does not take. *)

val run : t -> Bson.t -> Bson.t
(** The value for a document, or {!missing}.
    @raise Refused.Refused where MongoDB fails too: a string in [$add], a division by zero. *)

val fields : Bson.t -> string list option
(** The top-level fields that an expression, or a document of several, reads; [None] for the whole document. *)

val missing : Bson.t
(** Stands for the absence of a value. Compare with [==]. *)

val truthy : Bson.t -> bool
(** Everything but false, zero, null and {!missing}. *)

val convert : string -> Bson.t -> Bson.t
(** [$convert] to a type by its name. *)
