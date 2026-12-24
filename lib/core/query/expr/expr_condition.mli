(** An expression as a condition of a selector, which is what [$expr] makes of it. *)

val read : Vars.t -> Bson.t -> Selector.node
(** The test, with what is known of single fields if a document passes it: what the expression compares with a constant can be asked of a document that is not
    decoded, and an index can find it. One that is the same for all documents is no test, but [And []] or [Or []].
    @raise Refused.Refused as {!Expr.compile} does *)
