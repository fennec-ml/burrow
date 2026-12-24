(** Expressions that functions in JavaScript compute, see {!Script}.

    {[
      let vars = Query.Vars.(scripted none) in
      let body = "function(price) { return price * 1.19 }" in
      let spec = Bson.doc [ ("body", Bson.str body); ("args", Bson.array [ Bson.str "$price" ]); ("lang", Bson.str "js") ] in
      Query.Expr.run (Query.Expr.compile ~vars (Bson.doc [ ("$function", spec) ])) order
    ]} *)

val text : wrong:(unit -> string) -> computed:(unit -> string) -> Bson.t -> string
(** That of a function, which must not be [computed], or be anything else that is [wrong]. *)

val read : Term.call -> Term.t
(** [$function].
    @raise Refused.Refused where MongoDB refuses it, or where there can be no functions *)

val emitting : Term.call -> Term.t
(** [$_internalJsEmit], as [mapReduce] has it: an array of what its [map] emits for a document, [{k, v}] each. *)
