(** A [$group] of which a storage engine can do each part where the documents lie: it makes groups of the values of some expressions, and of those of others each
    group has a sum or the like.

    {[
      match Query.Aggregate.grouping pipeline with
      | Some (front, grouping, rest) -> group_where_they_lie ~front grouping |> Query.Aggregate.run rest
      | None -> Query.Aggregate.run pipeline documents
    ]} *)

(** Which ones of a group count.
    @canonical Burrow_core.Query.Grouping.ranking *)
type ranking = Accumulator.ranking =
  | First_ones  (** those that come first in an order *)
  | Last_ones  (** those that come last, which stay in it *)
  | Least_ones  (** the least values that are not null *)
  | Greatest_ones  (** and the greatest, which begin with the greatest one *)

(** What a group has of the values of an expression.
    @canonical Burrow_core.Query.Grouping.fold *)
type fold = Accumulator.what =
  | Sum of Expr.t  (** of a constant 1, if it counts *)
  | Average of Expr.t
  | Min of Expr.t
  | Max of Expr.t
  | First of Expr.t  (** which is only computed where a group begins *)
  | Last of Expr.t
  | Push of Expr.t
  | Add_to_set of Expr.t
  | Deviation_of_all of Expr.t  (** the standard deviation, *)
  | Deviation_of_some of Expr.t  (** or what a sample says of it *)
  | Ranked of { ranking : ranking; most : int; order : (Expr.t * int) list; value : Expr.t; single : bool }
      (** The values of so many documents, or, if it is a [single] one, that and no array. What they are ranked by goes up with 1, and down with -1; if it is
          nothing they are in the order in which they come. *)
  | Shares of { input : Expr.t; shares : float list; single : bool }  (** the numbers at these percentiles, which are from 0 to 1 *)
  | Other  (** none of these *)

(** What the values of [by] make of the [_id]. If it is one, null and a missing value are the same, and it is null.
    @canonical Burrow_core.Query.Grouping.id *)
type id =
  | Constant of Bson.t  (** there are none *)
  | Itself  (** the only one *)
  | Fields of string list  (** a document with these fields. Of several, what is missing is left out. *)
  | Left_out  (** there are none, and the group has no [_id] *)

type t = private {
  by : Expr.t list;  (** those whose values make a group *)
  folds : fold list;  (** and none is [Other] *)
  id : id;
  names : string list;  (** of the folds *)
}
(** @canonical Burrow_core.Query.Grouping.t *)

val of_group : Group.t -> t option
(** [None] if one of its accumulators is [Other], or if it has very many. *)

val of_count : string -> t
(** What a [$count] makes of all: one group, if there is any document, with this field alone. *)

val count : fold -> int option
(** That much for each document. *)

(** {2 One document of each group}

    The newest order of each customer, and only the customers there are: neither has to look at more than one document of a group, if somebody
    knows how to find that. *)

type single = {
  by : string list;  (** the fields that make a group *)
  order : (string * int) list;
      (** The document that counts comes first in this order, with 1 or -1 for each field. As in a sort [$natural] is how they lie. If there is
          none any document will do. *)
  apart : string list;  (** where one that has a null, or nothing, there does not say enough of the group, and is wanted with the next one *)
  elements : bool;  (** each element of an array is a value of its own, as for [distinct]; or else the array is one *)
  counted : bool;  (** how many documents each group has is wanted as well, and {!of_group} has what else *)
}
(** @canonical Burrow_core.Query.Grouping.single *)

val of_values : string -> single
(** Any document for each value of this field, and so for each element of an array. *)

val single : sort:(string * int) list -> Group.t -> (single * [ `First | `Last ]) option
(** If the group is the same for the document of each that counts as for all of them; and whether that is to come to it as the first of its group, or behind the
    others that are wanted.
    @param sort the order in which the documents come to it, and [$natural] if they have none *)
