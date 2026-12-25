(** The stages that look at one document after the other, and those that need no more than an order.

    {[
      let _, first_lines = Stage.unwind (Bson.str "$lines") in
      Flow.run (Flow.compose [ first_lines; Flow.limit 10 ]) (List.to_seq orders)
    ]}
    @raise Refused.Refused in all of them for what they do not take *)

val of_spec : Bson.t -> string * Bson.t
(** The name of a stage and what it is given. The name is one that MongoDB knows. *)

val most : int
(** So many stages can a pipeline have. *)

val check_length : Bson.t list -> unit
(** No pipeline has more than 1000 stages. *)

(** {2 One document for each} *)

(** What a document becomes: one with other fields, or what an expression makes of it, which has to be a document. It keeps
    what is {!Scored} beside it. *)
type how = Fields of Projection.t | Root of Expr.t | With_score of how

val apply : how -> Bson.t -> Bson.t

type change = {
  how : how;
  fate : string -> Projection.fate;  (** what becomes of a field, or of what is inside of one *)
  reads : string list option;  (** the paths that the result depends on, but for what is kept with all other fields *)
}

val change : ?vars:Vars.t -> ?late:bool -> string -> Bson.t -> change option
(** [$project], [$set], [$addFields], [$unset], [$replaceRoot] and [$replaceWith]; [None] for the others. For [late] see
    {!Expr.compile}. *)

val update : ?vars:Vars.t -> Bson.t list -> Bson.t -> Bson.t
(** An update given as a pipeline, which has only these. It computes nothing before it has a document. *)

(** {2 More of them, or fewer} *)

type unwinding = {
  at : string;  (** takes the array at this path apart *)
  keeps : bool;  (** also a document that has no element there *)
  index : string option;  (** where it puts the number of the element *)
}
(** @canonical Burrow_core.Query.Aggregate.unwinding *)

val unwind : Bson.t -> unwinding * Flow.stage
val redact : ?vars:Vars.t -> Bson.t -> Flow.stage
val count : Bson.t -> Flow.stage

(** {2 In an order}

    These are given how many documents are wanted, if that is known, and hold no more than twice as many. *)

val sort : ?vars:Vars.t -> Bson.t -> string list * (int option -> Flow.stage)
(** With the paths that it sorts by. *)

val sample : Bson.t -> int option * Flow.stage
(** How many documents a [$sample] wants, or [None] for more than there can be. *)

