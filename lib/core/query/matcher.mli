(** Selectors: which documents a query is about.

    A selector is read once, by {!compile}, and what MongoDB would refuse is refused there. {!matches} then does little for each
    document, and for most conditions it allocates nothing.

    {[
      let adults = Query.Matcher.compile (Bson.doc [ ("age", Bson.doc [ ("$gte", Bson.int 18) ]) ]) in
      List.filter (Query.Matcher.matches adults) people
    ]}

    Everything MongoDB has is here. A [$where] needs a library of its own, see {!Script}. [$near] keeps what is in range; {!val-near} has the order. A [$text]
    needs an index, see {!val-text}. *)

type t
(** @canonical Burrow_core.Query.Matcher.t *)

val compile : ?vars:Vars.t -> Bson.t -> t
(** Variables are for [$expr], and the collation is for everything.
    @raise Refused.Refused for an operator that does not exist or an operand it cannot take. *)

val plain : ?vars:Vars.t -> Bson.t -> t
(** The same with as much of {!Vocabulary} as is there. *)

val matches : t -> Bson.t -> bool

val passes : Selector.test -> Bson.t -> bool
(** The same for a part of a {!test}. *)

val all : t
(** Matches everything, as [{}] does. *)

val is_all : t -> bool

val both : t -> t -> t
(** What the first one asks, from near to far if it has a [$near], and the other one as well. *)

val source : t -> Bson.t
(** What it was compiled from, *)

val compiled_with : t -> Vars.t
(** with which variables, *)

val collation : t -> Collation.t option
(** and by which one its texts are compared. *)

val paths : t -> string list option
(** The paths the answer depends on, see {!Expr.paths}; [None] when that is the whole document. Who asks for what is missing in a field also asks what
    that is. *)

val fields : t -> string list option
(** The top-level fields among them. *)

val position : t -> Bson.t -> int option
(** The element that made a matching document match: what [$] stands for in an update or a projection. *)

val places : t -> Selector.test list
(** The conditions that tell it, each an {!Selector.At}: the first one of these that some element has met. *)

val check_positional : t -> unit
(** For a projection with [$], beside which no condition may be about more than one field.
    @raise Refused.Refused for [$expr], [$jsonSchema] and [$text] *)

type near = { field : string; centre : Geo.centre; others : t  (** what else is asked *) }

val near : t -> near option
(** From where the documents are to come, from near to far, if the selector has a [$near]. *)

val unordered : t -> t
(** All that are in the range of its [$near], in any order. *)

val check_unordered : t -> unit
(** @raise Refused.Refused if it has a [$near], for where nobody asks for an order *)

val refuse_order : unit -> 'a
(** How that is said. *)

val distance : near -> Bson.t -> float
(** How far the nearest place of a document is, and infinity if it has none. *)

(** {2 What a selector says}

    The planner and upserts read it, and lib/raw does from C. *)

val node : t -> Selector.node
val test : t -> Selector.test

val vouched : string list -> t -> t
(** For documents that come from an index of the shapes in these fields, which has refused what is none: then {!test} says so, and lib/raw
    need not doubt them. *)

val id : ?collation:Collation.t -> t -> Bson.t option
(** The [_id] that it asks for, if it asks for nothing else, as {!Selector.values} has it. [collation] is the one of the collection. *)

val simplified : t -> Selector.node
(** See {!Selector.simplify}. *)

val of_nodes : t -> Selector.node list -> t
(** What meets all of these, which are parts of that selector. *)

type text = {
  asked : Text_index.asked;
  beside : Selector.node list;  (** what has to hold together with it *)
  around : Selector.node list option;  (** if it stands in an [$or], what has to hold beside that *)
}
(** @canonical Burrow_core.Query.Matcher.text *)

val text : t -> text option
(** [None] too if it does not matter what it finds: beside an [{$in: []}], which nothing can meet, or an [{}] in an [$or]. *)

val has_text : t -> bool
(** Whether there is a [$text] at all, which needs an index even then, and whose score can be asked for. *)

val with_text : t -> Selector.node -> t
(** Asks this in the place of the [$text]. *)

val is_condition : Bson.t -> bool
(** Whether it asks something of a value, as a pattern and [{$gt: 1}] do, and is no selector and no value to equal. *)

val element : ?collation:Collation.t -> Bson.t -> Selector.inner * (Bson.t -> bool)
(** What [{$elemMatch: _}] asks of each element, and whether one meets it. *)
