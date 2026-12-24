(** [$group] and the stages that are a [$group] with a key of their own.

    {[
      let by_city = Group.compile (Bson.doc [ ("_id", Bson.str "$city"); ("people", Bson.doc [ ("$sum", Bson.int 1) ]) ]) in
      Flow.run (Group.flow by_city) (List.to_seq people)
    ]} *)

type t = private {
  spec : Bson.t;  (** of a [$bucket] with [groupBy] as the [_id] *)
  id : Expr.t;
  key : Bson.t -> Bson.t;  (** the [_id] of the group that a document belongs to *)
  outputs : (string * Accumulator.t) array;
  collation : Collation.t option;
}
(** @canonical Burrow_core.Query.Group.t *)

val compile : ?vars:Vars.t -> Bson.t -> t
(** @raise Refused.Refused for what no [$group] is given *)

val flow : t -> Flow.stage
(** The groups come out in the order in which their first documents came. MongoDB promises none. *)

val bucket : ?vars:Vars.t -> without:int -> Bson.t -> t
(** The [$group] that a [$bucket] is, before it sorts by the [_id].
    @param without what a value without a bucket is refused with *)

val written : t -> Bson.t
(** The specification, with an [_id] that says which bucket as MongoDB does: it tries one after the other. *)

val bucket_auto : ?vars:Vars.t -> Bson.t -> Flow.stage

val by_count : Bson.t -> Bson.t
(** The specification of the [$group] that [$sortByCount] is, before it sorts by [count]. *)
