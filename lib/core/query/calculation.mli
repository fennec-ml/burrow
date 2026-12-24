(** What is asked of very many documents, as data: so a storage engine can do it field by field instead of document by document, and where they lie.

    Every field has a number, and whatever is asked says of which. This one asks for the sum of [amount] for each [shop], of the documents that pass a
    selector:

    {[
      let of_shops = Bson.doc [ ("$group", Bson.doc [ ("_id", Bson.str "$shop"); ("sum", Bson.doc [ ("$sum", Bson.str "$amount") ]) ]) ] in
      let grouping, _ = Option.get (Query.Aggregate.grouping (Query.Aggregate.compile [ of_shops ])) in
      Query.Calculation.of_grouping ~test:(Query.Matcher.test selector) grouping
    ]}

    lib/raw does it, in C, which knows the order of the constructors and fields here. *)

type test =
  | Field of int * Selector.test  (** an [At] or a [Value], and its field *)
  | All of test list
  | Any of test list
  | Not_all of test list
  | None_of of test list
  | Unsure  (** ask {!Matcher.matches} *)

type kind =
  | Total  (** what a sum and an average need *)
  | Least  (** but for null *)
  | Greatest
  | First
  | Last

type fold = { kind : kind; field : int  (** -1 is the whole document *) }

type t = {
  fields : Path.t array;  (** through documents only: a number in a path is the name of a field *)
  deciding : int;  (** so many of the fields, the first ones, are those of the test *)
  test : test option;  (** which documents count *)
  by : int array;  (** the fields whose values make a group. If it is one, null and a missing value are the same. *)
  folds : fold array;
  elements : Path.t option;  (** each value at this path is a group: that of the only field, or each element if there are arrays *)
  computed : (Formula.t * (int -> Expr.t)) option;
      (** What is computed of the fields. The results of the formula are more fields, with the numbers behind those of the others, and each is also there as it is
          for one document. *)
}
(** @canonical Burrow_core.Query.Calculation.t *)

(** {2 A group} *)

(** What becomes of the folds, which several can share.
    @canonical Burrow_core.Query.Calculation.output *)
type output =
  | Documents of int  (** this number for each document *)
  | Sum of int  (** of the fold with this number, a [Total] *)
  | Average of int
  | Value of int

val of_grouping : ?collation:Collation.t -> ?test:Selector.test -> Grouping.t -> t * output list
(** With an output for each of its folds.
    @param collation the one by which the test was compiled *)

val result : documents:int -> total:(int -> Total.t) -> value:(int -> Bson.t) -> output -> Bson.t
(** For a group of so many documents. *)

type column = { reads : string list option;  (** of a document, as {!Expr.paths} has it *) value : Bson.t -> Bson.t }

val column : t -> int -> column
(** What a document has in the field with this number, as an expression finds it: an array on the way makes one of all that is in it, and {!Fold.missing}
    is for nothing. With [elements] it is an array of all these. *)

(** {2 A distinct} *)

val of_values : ?collation:Collation.t -> ?test:Selector.test -> Path.t -> t option
(** [None] if the path is so long that it is better followed elsewhere. *)
