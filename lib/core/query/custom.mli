(** What functions in JavaScript make of the documents of a group, see {!Script}.

    {[
      let take, make = Custom.accumulator ~vars:Query.Vars.(scripted none) spec in
      let total = make (Bson.str "shoes") in
      List.iter (fun order -> total.add (take order)) orders;
      total.result ()
    ]}

    Each is what counts of a document, and a fresh one for the group with this key: see {!Accumulator}. *)

val accumulator : ?vars:Vars.t -> Bson.t -> (Bson.t -> Bson.t) * (Bson.t -> Fold.t)
(** [$accumulator].
    @raise Refused.Refused where MongoDB refuses it, or where there can be no functions *)

val reducing : ?vars:Vars.t -> Bson.t -> (Bson.t -> Bson.t) * (Bson.t -> Fold.t)
(** [$_internalJsReduce], as [mapReduce] has it: of what {!Func.emitting} gives. *)
