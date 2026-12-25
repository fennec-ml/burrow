(** What a selector says when it has been read. {!Matcher} reads it, and there is how it is asked of documents.

    {[
      match Query.Matcher.(simplified (compile (Ejson.of_string {|{"stock": {"$lt": 5}}|}))) with
      | Field (field, Lt most) -> Some (field, most) (* "stock", 5 *)
      | _ -> None
    ]}

    The planner and upserts look into it, and lib/raw does from C: it knows the order of the constructors and of their fields. *)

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
      (** One of the first six or a [Beyond], with a text in it, as it was written and with sort keys. Those are for what the collation sees of a
          value, and the patterns of an [In] for the value itself. *)
  | Beyond of { bound : Bson.t; below : bool; equal : bool }
      (** As an expression compares: values of all types come before the bound or behind it, an array is one of them, and nothing comes before
          null. *)
(** @canonical Burrow_core.Query.Selector.condition *)

(** What [$elemMatch] asks of an element, or of its fields.
    @canonical Burrow_core.Query.Selector.inner *)
and inner = Itself of condition list | Within of test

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
  | Value of { path : Path.t; missing : bool; expr : Expr.t; condition : condition }
      (** [condition], asked of what an expression has at the path: just the value there. [expr] asks that of a whole document. Only OCaml does
          if there is an array on the way. *)
  | Asks of Expr.t  (** which has to be {!Expr.truthy} *)
  | Runs of Script.condition  (** a function in JavaScript *)
(** @canonical Burrow_core.Query.Selector.test *)

(** @canonical Burrow_core.Query.Selector.node *)
type node =
  | Field of string * condition
  | And of node list
  | Or of node list
  | Nor of node list
  | Text of Text_index.asked  (** can be asked of a document {!Matcher.with_text} only *)
  | Doc of {
      reads : string list option;  (** the paths that it reads, if they are known *)
      test : test;
      known : node option;  (** what holds if this does, for who looks for an index *)
    }

val whole : ?reads:string list -> (Bson.t -> bool) -> node
(** What only OCaml can ask. *)

val simplify : node -> node
(** As MongoDB simplifies it: without the parts that do not matter, and [{$or: [{a: 1}, {a: 2}]}] is an [$in]. Every document
    meets [And []] and none [Or []]. *)

(** {2 A value against a condition} *)

val meets : condition -> Bson.t -> bool
(** Whether a value itself meets it, arrays not opened. What the condition alone says is found out once. *)

val holds : condition list -> Bson.t -> bool
(** Whether it meets them all. *)

val missing : condition -> bool
(** Whether a document without the field meets it. *)

val opens : condition -> bool
(** Whether the elements of an array are asked too. *)

val computes : test -> bool
(** Whether there is an [Asks] or a [Runs] in it. Those can fail, so what does not compute is asked before them. *)

val truncated : Bson.t -> int64 option
(** The whole number that a [Mod] sees. *)

val bit : Bson.t -> (int -> bool) option
(** What bit a value has at a position, if it has bits. A number goes on with its sign. *)

(** {2 Texts in the order of a collation} *)

val equal : Bson.t -> condition

val compared : Collation.t option -> (Bson.t -> condition) -> Bson.t -> condition
(** What this makes of a constant, for a value as the collation has it. *)

val one_of : Collation.t option -> Bson.t list -> Pattern.t list -> condition
(** An [In]. *)

val written : condition -> condition * Collation.t option
(** As it was written, and the collation that it compares by, if that matters. *)

val of_keys : Collation.t option -> condition -> condition option
(** The condition for values as an index with this collation has them, which are their sort keys instead of texts. [None] if it is about
    texts and they are compared by something else. *)

val of_entries : Collation.t option -> condition -> condition option
(** The same, for whoever looks into an index.
    @raise Refused.Refused (201) for a [Symbol] that is compared as a text, for no index with a collation has one, see {!Collation.entry} *)

val values : ?collation:Collation.t -> condition -> Bson.t list option
(** Those that it lets through and no others, if it names them, as {!of_keys} has it. *)
