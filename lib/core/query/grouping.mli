(** A [$group] that reads nothing but fields, so that a storage engine can do it where the documents lie.

    {[
      match Query.Aggregate.grouping pipeline with
      | Some (grouping, rest) -> group_where_they_lie grouping |> Query.Aggregate.run rest
      | None -> Query.Aggregate.run pipeline documents
    ]} *)

type fold =
  | Count of int  (** a [$sum] of this number: that much for each document *)
  | Sum of Path.t
  | Average of Path.t
  | Min of Path.t option  (** as for the others, [None] is the whole document: [$$ROOT] *)
  | Max of Path.t option
  | First of Path.t option
  | Last of Path.t option

type t = private {
  by : Path.t list;  (** the values that make a group. If it is one, null and a missing value are the same. *)
  folds : fold list;
  id : Bson.t option list -> Bson.t;  (** from those values *)
  names : string list;
}
(** @canonical Burrow_core.Query.Grouping.t *)

val of_group : Bson.t -> t option
(** From what a [$group] is given that [Group] can read; [None] if it asks for more. *)

val document : t -> by:Bson.t option list -> Bson.t list -> Bson.t
(** What a group becomes, from the values of [by] and of [folds]. *)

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

val single : sort:(string * int) list -> Bson.t -> (single * [ `First | `Last ]) option
(** From what a [$group] is given, if the group is the same for the document of each that counts as for all of them; and whether that is to come
    to it as the first of its group, or behind the others that are wanted.
    @param sort the order in which the documents come to it, and [$natural] if they have none *)
