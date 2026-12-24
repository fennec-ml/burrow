(** What an expression reads of a document.

    {[
      Reads.paths (Ejson.of_string {|{"$sum": {"$map": {"input": "$items", "in": "$$this.price"}}}|})
      (* Some [ "items."; "items.price" ], where the first stands for how many there are *)
    ]} *)

val paths : Bson.t -> string list option
(** See {!Expr.paths}. *)
