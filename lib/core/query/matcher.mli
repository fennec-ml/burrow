(** Selectors: which documents a query is about.

    A selector is read once, by {!compile}, and what MongoDB would refuse is refused there. {!matches} then does little for each
    document, and for most conditions it allocates nothing.

    {[
      let adults = Query.Matcher.compile (Bson.doc [ ("age", Bson.doc [ ("$gte", Bson.int 18) ]) ]) in
      List.filter (Query.Matcher.matches adults) people
    ]}

    Everything MongoDB has is here except [$where]. [$near] keeps what is in range; {!near} has the order. A [$text] needs an index, see {!text}. *)

type t

val compile : ?vars:Vars.t -> Bson.t -> t
(** Variables are for [$expr], and the collation is for everything.
    @raise Refused.Refused for an operator that does not exist or an operand it cannot take. *)

val matches : t -> Bson.t -> bool

val all : t
(** Matches everything, as [{}] does. *)

val is_all : t -> bool

val both : t -> t -> t
(** What the first one asks, from near to far if it has a [$near], and the other one as well. *)

val source : t -> Bson.t
(** What it was compiled from. *)

val paths : t -> string list option
(** The paths the answer depends on, see {!Expr.paths}; [None] when that is the whole document. *)

val fields : t -> string list option
(** The top-level fields among them. *)

val position : t -> Bson.t -> int option
(** The element that made a matching document match: what [$] stands for in an update or a projection. *)

val check_positional : t -> unit
(** For a projection with [$], beside which no condition may be about more than one field.
    @raise Refused.Refused for [$expr], [$jsonSchema] and [$text] *)

type near = { field : string; centre : Geo.centre; others : t  (** what else is asked *) }

val near : t -> near option
(** From where the documents are to come, from near to far, if the selector has a [$near]. *)

val distance : near -> Bson.t -> float
(** How far the nearest place of a document is, and infinity if it has none. *)

(** {2 What a selector says}

    The planner and upserts read these, and lib/raw reads them from C: it knows the order of the constructors and of their
    fields. *)

type condition =
  | Eq of Bson.t
  | Lt of Bson.t
  | Lte of Bson.t
  | Gt of Bson.t
  | Gte of Bson.t
  | In of Bson.t array * Pattern.t list  (** the values sorted and distinct *)
  | Regex of Pattern.t
  | Exists
  | Type of int list  (** one of these, as {!Schema.type_code} numbers them *)
  | Size of int
  | Mod of { divisor : int64; remainder : int64 }
  | Bits of { set : bool; all : bool; at : int list }  (** all of these bits, or any, are set, or clear *)
  | Not of condition list  (** not all of them *)
  | Element of { inner : inner; test : Bson.t -> bool }  (** an array with an element that passes [test], which is [inner] compiled *)
  | Place of Geo.t  (** where on earth *)
  | Near of Geo.centre  (** asked of a document, for the nearest of its places counts *)
  | Never
  | Collated of { by : Collation.t; condition : condition; keys : condition }
      (** One of the first six, with a text in it, as it was written and with sort keys. Those are for what the collation sees of a value,
          and the patterns of an [In] for the value itself. *)

and inner = Itself of condition list | Within of test  (** what [$elemMatch] asks of an element, or of its fields *)

(** A selector as it is run: every path is parsed, and what a missing field means is known. *)
and test =
  | At of {
      path : Path.t;
      opens : bool;  (** the elements of an array are asked too *)
      missing : bool;  (** the answer when there is no such field *)
      holds : Bson.t -> bool;  (** [condition], compiled *)
      condition : condition;  (** never a [Not] *)
    }
  | All of test list
  | Any of test list
  | Not_all of test list
  | None_of of test list
  | Whole of (Bson.t -> bool)

type node =
  | Field of string * condition
  | And of node list
  | Or of node list
  | Nor of node list
  | Text of Text_index.asked  (** can be asked of a document {!with_text} only *)
  | Doc of { reads : string list option; holds : Bson.t -> bool }

val node : t -> node
val test : t -> test

val vouched : string list -> t -> t
(** For documents that come from an index of the shapes in these fields, which has refused what is none: then {!test} says so, and lib/raw
    need not doubt them. *)

val of_keys : Collation.t option -> condition -> condition option
(** The condition for values as an index with this collation has them, which are their sort keys instead of texts. [None] if it is about
    texts and they are compared by something else. *)

val values : ?collation:Collation.t -> condition -> Bson.t list option
(** Those that it lets through and no others, if it names them, as {!of_keys} has it. *)

val id : ?collation:Collation.t -> t -> Bson.t option
(** The [_id] that it asks for, if it asks for nothing else, as {!values} has it. [collation] is the one of the collection. *)

val written : condition -> condition * Collation.t option
(** As it was written, and the collation that it compares by, if that matters. *)

val simplified : t -> node
(** As MongoDB simplifies it: without the parts that do not matter, and [{$or: [{a: 1}, {a: 2}]}] is an [$in]. Every document
    meets [And []] and none [Or []]. *)

val of_nodes : Bson.t -> node list -> t
(** What meets all of these, of this selector. *)

type text = {
  asked : Text_index.asked;
  beside : node list;  (** what has to hold together with it *)
  around : node list option;  (** if it stands in an [$or], what has to hold beside that *)
}

val text : t -> text option

val with_text : t -> node -> t
(** Asks this in the place of the [$text]. *)

val is_condition : Bson.t -> bool
(** Whether it asks something of a value, as a pattern and [{$gt: 1}] do, and is no selector and no value to equal. *)

val holds : condition list -> Bson.t -> bool
(** Whether a value itself meets them all, arrays not opened. *)

val missing : condition -> bool
(** Whether a document without the field meets it. *)

val element : ?collation:Collation.t -> Bson.t -> Bson.t -> bool
(** The test that [{$elemMatch: _}] puts to each element. *)
