(** The stages that look at one document after the other, and those that need no more than an order.

    {[
      let first_lines = Stage.unwind (Bson.str "$lines") in
      Flow.run (Flow.compose [ first_lines; Flow.limit 10 ]) (List.to_seq orders)
    ]}
    @raise Refused.Refused in all of them for what they do not take *)

val of_spec : Bson.t -> string * Bson.t
(** The name of a stage and what it is given. The name is one that MongoDB knows. *)

val check_length : Bson.t list -> unit
(** No pipeline has more than 1000 stages. *)

(** {2 One document for each} *)

type change = {
  apply : Bson.t -> Bson.t;
  keeps : string -> bool;  (** whether a top-level field comes out as it went in *)
  reads : string list option;  (** the paths that the result depends on, but for what is kept with all other fields *)
  copied : Projection.t option;  (** what does the same, if it only copies: see {!Projection.copies} *)
}

val change : ?vars:Vars.t -> ?late:bool -> string -> Bson.t -> change option
(** [$project], [$set], [$addFields], [$unset], [$replaceRoot] and [$replaceWith]; [None] for the others. For [late] see
    {!Expr.compile}. *)

val update : ?vars:Vars.t -> Bson.t list -> Bson.t -> Bson.t
(** An update given as a pipeline, which has only these. It computes nothing before it has a document. *)

(** {2 More of them, or fewer} *)

val unwind : Bson.t -> Flow.stage
val redact : ?vars:Vars.t -> ?asked:bool -> Bson.t -> Flow.stage
val count : Bson.t -> Flow.stage

(** {2 In an order}

    These are given how many documents are wanted, if that is known, and hold no more than twice as many. *)

val sort : ?vars:Vars.t -> Bson.t -> string list * (int option -> Flow.stage)
(** With the paths that it sorts by. *)

val sample : Bson.t -> Flow.stage
