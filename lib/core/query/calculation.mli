(** What is asked of very many documents, as data: so a storage engine can do it field by field instead of document by document, and where they lie.

    Every field has a number, and whatever is asked says of which. This one asks for the sum of [amount] for each [shop], of the documents that pass a
    selector:

    {[
      let of_shops = Bson.doc [ ("$group", Bson.doc [ ("_id", Bson.str "$shop"); ("sum", Bson.doc [ ("$sum", Bson.str "$amount") ]) ]) ] in
      let front, grouping, _ = Option.get (Query.Aggregate.grouping (Query.Aggregate.compile [ of_shops ])) in
      Query.Calculation.of_grouping ~test:(Query.Matcher.test selector) ~front grouping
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
  | Each  (** all that are there, one after the other *)
  | Each_once  (** and of those that are the same only the first one *)
  | Moments  (** how far the numbers among them are from their mean *)
  | First_ones  (** these four as {!Grouping.ranking} has them *)
  | Last_ones
  | Least_ones
  | Greatest_ones
  | Numbers  (** all of them, as doubles *)

type rank = { most : int; order : (int * bool) array  (** fields, and whether that one goes down. None of their arrays is looked into. *) }

type fold = { kind : kind; field : int;  (** -1 is the whole document *) rank : rank option  (** for those four *) }

(** What a field of a group has, once all documents are there.
    @canonical Burrow_core.Query.Calculation.output *)
type output =
  | Documents of int  (** their number, so many times: an int, a long or a double, whatever it takes *)
  | Sum of int  (** of the fold with this number, a [Total] *)
  | Average of int
  | Value of int  (** null, if no document had one *)
  | Elements of int  (** an array of those of an [Each] or an [Each_once] *)
  | Deviation_of_all of int  (** the standard deviation, from [Moments]. Null, if there is no number, *)
  | Deviation_of_some of int  (** or for a sample not two of them *)
  | Key of int  (** what they have in the field with this place in [by], or null *)
  | Keys of (string * int) list  (** a document of those. If it is one it can be null, and of several, what is missing is left out. *)
  | Constant of string  (** the only field of this encoded document *)
  | Ranked of int * bool  (** an array of what a fold with a [rank] has, or the only one, which is null if there is none *)
  | Shares of int * bool * float list  (** The [Numbers] at these percentiles, each null if there is none: in an array, or the only one. *)

(** What becomes of the documents that count.
    @canonical Burrow_core.Query.Calculation.result *)
type result =
  | Groups of {
      by : int array;  (** the fields whose values make a group. If it is one, null and a missing value are the same. *)
      folds : fold array;
      elements : Path.t option;  (** each value at this path is a group: that of the only field, or each element if there are arrays *)
      outputs : (string * output) array;  (** the fields of the document that a group becomes *)
    }
  | Rows of {
      order : Sorter.t;
      places : int array;  (** its fields, one after the other *)
      skip : int;
      most : int;
      turned : bool;  (** of those that are the same in all of them the last one comes first *)
    }  (** they stay as they are, in this order and no more than so many of them *)
  | Number  (** nobody asks for more than how many they are *)

(** What a document has somewhere, as OCaml finds it. *)
type column = {
  reads : string list option;  (** of a document, as {!Expr.paths} has it *)
  value : int list -> Bson.t -> Bson.t;  (** for a row of {!unwound} with the numbers of its element, and of those that it is in: its own first *)
}

type computed = (Formula.t * (int -> column)) option
(** What is computed of the fields. The results of the formula are more fields, with the numbers behind those of the others, and each is also there as it is for one
    document. A document counts only if the gates among them are true. *)

(** Where the document of an element has a field. *)
type place =
  | Element  (** that is the element *)
  | Its_number  (** and that its place in the array: a long, or null for who was in none *)
  | Above of int  (** the row that has the array has it, in the field with this number *)
  | Inside of int  (** the element has it, at this path in there *)

type unwound = {
  array : int;  (** in this field of the rows above. None of the arrays that lead to it is looked into: there is nothing then. *)
  names : int;  (** so many has its path *)
  keeps : bool;  (** who has no element is a row as well *)
  inside : Path.t array;
  fields : Path.t array;
  places : place array;  (** of each of these fields *)
  computed : computed;
  seen : string list option -> (Bson.t -> Bson.t) -> column;  (** what something finds in the document that a [$unwind] makes, which reads this much of it *)
}
(** What a [$unwind] in front of a group makes: more rows, one of each element of an array. *)

type t = {
  fields : Path.t array;  (** through documents only: a number in a path is the name of a field *)
  deciding : int;  (** so many of the fields, the first ones, are those of the test *)
  test : test option;  (** which documents count *)
  own : int;  (** so many of the gates, the first ones, are also part of that: what it computes *)
  computed : computed;
  result : result;
  unwound : unwound list;  (** Behind that, one after the other: the last ones are those that the result is made of, and its fields are theirs. *)
}
(** @canonical Burrow_core.Query.Calculation.t *)

val reads_only_fields : t -> bool
(** Whether the [fields] are all that has to be known of a document, but for single values that only OCaml knows. So who has them in some other place, as an
    index has, can do without the documents. *)

(** {2 A group} *)

val of_grouping : ?collation:Collation.t -> ?test:Selector.test -> ?front:Pipeline.t -> Grouping.t -> t option
(** @param collation the one by which the test was compiled
    @param front
      Stages between the test and the group that let a document through, or make another one of it, or one of each element. Of a name that a document has twice only the
      first value is there for them: none is left once a stage has taken it away.
    @return [None] if one of these does something that has to be done in OCaml for each document, for then all the rest is better done there as well *)

val gates_before : Pipeline.t -> (int * int) list
(** Of each of the stages in [front], and of the group behind them, how many [$unwind] are before it, and how many [$match] behind the last of these a document has to
    get through to come so far. *)

val of_order : ?collation:Collation.t -> ?test:Selector.test -> ?by_id:bool -> Sorter.t -> skip:int -> most:int -> t option
(** [None] if one of its paths is so long that it is better followed elsewhere.
    @param by_id for documents that come in the order of their [_id], which has not to be read then: of two that are the same otherwise it only says which one
    came first *)

val of_test : ?collation:Collation.t -> Selector.test -> t
(** How many documents pass. *)

val column : ?level:int -> t -> int -> column
(** What a document, or one that so many [$unwind] have made, has in the field with this number, as an expression finds it: an array on the way makes one of
    all that is in it, and {!Fold.missing} is for nothing. With [elements] it is an array of all these. *)

(** {2 A distinct} *)

val of_values : ?collation:Collation.t -> ?test:Selector.test -> Path.t -> t option
(** Each of them is the [_id] of a group. [None] if the path is so long that it is better followed elsewhere. *)

(** {2 Whatever is done with those that a query finds} *)

(** What is wanted of them. *)
type wanted =
  | How_many
  | Values of Path.t
  | Grouped of Pipeline.t * Grouping.t  (** with the stages in front *)
  | First of { order : Sorter.t; by_id : bool; skip : int; most : int }  (** themselves, see {!of_order} *)

val wanted : Aggregate.t -> wanted option
(** What the first stages of this pipeline want of the documents that come to it. *)

val of_ : wanted -> ?collation:Collation.t -> ?test:Selector.test -> unit -> t option
(** Also [None] if all of them count, and nobody wants more than their number. *)
