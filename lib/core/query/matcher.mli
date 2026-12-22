(** Selectors: which documents a query is about.

    A selector is read once, by {!compile}, and what MongoDB would refuse is refused there. {!matches} then allocates
    nothing.

    {[
      let adults = Query.Matcher.compile (Bson.doc [ ("age", Bson.doc [ ("$gte", Bson.int 18) ]) ]) in
      List.filter (Query.Matcher.matches adults) people
    ]}

    Everything MongoDB has is here except [$where] and [$text]. [$near] keeps what is in range; {!nearest} has the order. *)

type t

val compile : ?vars:Expr.vars -> Bson.t -> t
(** [vars] are for [$expr].
    @raise Refused.Refused for an operator that does not exist or an operand it cannot take. *)

val matches : t -> Bson.t -> bool

val all : t
(** Matches everything, as [{}] does. *)

val is_all : t -> bool

val source : t -> Bson.t
(** What it was compiled from. *)

val fields : t -> string list option
(** The top-level fields the answer depends on; [None] when that is the whole document. *)

val position : t -> Bson.t -> int option
(** The element that made a matching document match: what [$] stands for in an update or a projection. *)

val nearest : t -> (Bson.t -> float) option
(** For a [$near] selector, how far a document is from the point. *)

(** {2 What a selector says}

    The planner and upserts read these. *)

type condition =
  | Eq of Bson.t
  | Lt of Bson.t
  | Lte of Bson.t
  | Gt of Bson.t
  | Gte of Bson.t
  | In of Bson.t array * Pattern.t list  (** the values sorted and distinct *)
  | Regex of Pattern.t
  | Exists
  | Not of condition list  (** not all of them *)
  | Element of (Bson.t -> bool)  (** an array with such an element *)
  | Test of { array : bool; test : Bson.t -> bool }  (** any other; [array] for one that looks at an array as a whole *)
  | Never

type node =
  | Field of string * condition
  | And of node list
  | Or of node list
  | Nor of node list
  | Doc of (Bson.t -> bool)

val node : t -> node

val condition : Bson.t -> condition list
(** What the operand of a field asks: [{$gt: 1}], a pattern, or a value to equal.  *)

val holds : condition list -> Bson.t -> bool
(** Whether a value itself meets them all, arrays not opened. *)

val element : ?vars:Expr.vars -> Bson.t -> Bson.t -> bool
(** The test that [{$elemMatch: _}] puts to each element. *)

val schema : Bson.t -> Bson.t -> bool
(** [schema s] is the test that [{$jsonSchema: s}] makes. *)
