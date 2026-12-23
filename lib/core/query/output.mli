(** [$out] and [$merge], the last stage of a pipeline that writes what comes out into a collection.

    {[
      let totals = Query.Output.read "$merge" (Bson.doc [ ("into", Bson.str "totals"); ("whenMatched", Bson.str "replace") ]) in
      Query.Output.write (Query.Output.writing totals target) docs
    ]} *)

type t = private { db : string option; into : string; how : how }

and how
(** For {!write}. *)

val read : ?vars:Expr.vars -> string -> Bson.t -> t
(** Of the stage with this name, what it is given.
    @raise Refused.Refused *)

(** What the collection it writes to has, and has to do. *)
type target = {
  indexes : Key.spec list;  (** the one of [_id] need not be among them *)
  insert : Bson.t -> unit;
  update : Bson.t -> (Bson.t -> Bson.t) -> bool;  (** changes the document that matches a selector; whether there is one *)
  clear : unit -> unit;
}

type writing = Flow.sink

val writing : t -> target -> writing
(** Takes the documents while they come, see {!Aggregate.run}, and writes nothing before the first of them or the end. It is to be part
    of a transaction: one can be refused after others were written.
    @raise Refused.Refused if the target has no index that a [$merge] needs *)

val write : writing -> Bson.t list -> unit
(** Those that are all there: a pipeline that reads what it writes has to come to its end first. *)
