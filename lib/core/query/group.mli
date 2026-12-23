(** [$group] and the stages that are a [$group] with a key of their own.

    {[
      let by_city = Group.group (Bson.doc [ ("_id", Bson.str "$city"); ("people", Bson.doc [ ("$sum", Bson.int 1) ]) ]) in
      Flow.run by_city (List.to_seq people)
    ]} *)

val group : ?vars:Vars.t -> Bson.t -> Flow.stage
(** The groups come out in the order in which their first documents came. MongoDB promises none. *)

val bucket : ?vars:Vars.t -> without:int -> Bson.t -> Flow.stage
(** @param without what a value without a bucket is refused with *)

val bucket_auto : ?vars:Vars.t -> Bson.t -> Flow.stage

val by_count : Bson.t -> Bson.t
(** The [$group] that [$sortByCount] is, before it sorts by [count]. *)
