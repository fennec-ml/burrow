(** A [$group] that reads nothing but fields, so that a storage engine can do it where the documents lie.

    {[
      match Query.Grouping.of_stages pipeline with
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
  by : Path.t list;  (** the values that make a group, where a missing one is null *)
  folds : fold list;
  id : Bson.t list -> Bson.t;  (** from those values *)
  names : string list;
}

val of_stages : Bson.t list -> (t * Bson.t list) option
(** With the stages that are left. [None] for any other beginning, and for what is refused, so that {!Aggregate} says why. *)

val document : t -> by:Bson.t list -> Bson.t list -> Bson.t
(** What a group becomes, from the values of [by] and of [folds]. *)
