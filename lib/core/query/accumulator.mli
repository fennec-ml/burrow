(** The accumulators of [$group] and of windows. *)

type t = unit -> run
(** Makes a fresh one for each group. *)

and run = { step : Bson.t -> unit; result : unit -> Bson.t }

val compile : ?vars:Expr.vars -> Bson.t -> t
(** From [{$sum: "$price"}]. *)
