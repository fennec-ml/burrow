(** Which part of the language of queries a program knows: it can leave out expressions, [$jsonSchema], places and regular expressions, which are most of it.

    Whoever takes a query as BSON has all of it without asking: {!Matcher.compile} and its like bring it along, and so does {!Minimongo.create}. A page whose
    queries come from typed functions knows what is in them, and takes {!Minimongo.plain}. js_of_ocaml then leaves out whatever none of those functions needs:
    [Filter.contains] of [burrow.sift] brings {!patterns} along, and [Filter.raw] {!whole}.

    {[
      let is_over = Shell.doc "{ $expr: { $gt: [ '$spent', '$budget' ] } }" in
      Query.Vocabulary.whole ();
      Minimongo.fetch (Minimongo.find (Minimongo.plain ()) ~selector:is_over ()) = []
    ]} *)

val whole : unit -> unit
(** From now on nothing is missing. Costs nothing if that is so already. *)

val patterns : unit -> unit
(** The same for regular expressions alone. *)

val missing : int
(** The number of the refusal of what has been left out. *)

(** {2 For whoever reads a query}

    Each is that of its module, and refuses if it is not there. *)

val pattern : options:string -> string -> Pattern.t
val condition : Vars.t -> Bson.t -> Selector.node
val schema : Bson.t -> Selector.node

val place : string -> Bson.t -> Geo.t
(** From [$geoWithin], [$within] or [$geoIntersects], and the operand. *)

val centre : all:(string * Bson.t) list -> string * Bson.t -> Geo.centre
val nearest : Geo.centre -> Path.t -> Bson.t -> float * Bson.t
val reach : Geo.centre -> Geo.t

type expressions = { compile : vars:Vars.t -> late:bool -> Bson.t -> Expr.t; paths : Bson.t -> string list option }

val all : expressions

val known : expressions
(** Those that are there by the time that they are needed. *)
