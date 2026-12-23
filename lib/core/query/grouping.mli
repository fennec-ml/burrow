(** A [$group] that reads nothing but fields, so that a storage engine can do it where the documents lie.

    {[
      match Query.Aggregate.grouping pipeline with
      | Some (grouping, rest) -> (* group by [grouping.by], then run [rest] on what {!document} makes *)
      | None -> (* {!Aggregate} does all of it *)
    ]} *)

type fold =
  | Count of int  (** a [$sum] of this number: that much for each document *)
  | Sum of Path.t
  | Average of Path.t
  | Min of Path.t
  | Max of Path.t
  | First of Path.t
  | Last of Path.t

type t = private {
  by : Path.t list;  (** the values that make a group. If it is one, null and a missing value are the same. *)
  folds : fold list;
  id : Bson.t option list -> Bson.t;  (** from those values *)
  names : string list;
}

val of_group : Bson.t -> t option
(** From what a [$group] is given that {!Group} can read; [None] if it asks for more. *)

val document : t -> by:Bson.t option list -> Bson.t list -> Bson.t
(** What a group becomes, from the values of [by] and of [folds]. *)
