(** [$setWindowFields], [$densify] and [$fill]: what looks at a document's neighbours. *)

val fields : ?vars:Expr.vars -> Bson.t -> Bson.t list -> Bson.t list
val densify : Bson.t -> Bson.t list -> Bson.t list
val fill : ?vars:Expr.vars -> Bson.t -> Bson.t list -> Bson.t list
