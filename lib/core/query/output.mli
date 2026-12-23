(** [$out] and [$merge], the last stage of a pipeline that writes what comes out into a collection.

    {[
      let totals = Query.Output.read "$merge" (Bson.doc [ ("into", Bson.str "totals"); ("whenMatched", Bson.str "replace") ]) in
      Query.Output.write totals target docs
    ]} *)

type t = private {
  db : string option;
  into : string;
  series : Bson.t option;  (** the options of a time series, if [$out] is to write into one *)
  how : how;
}

and how
(** For {!write}. *)

val read : ?vars:Expr.vars -> string -> Bson.t -> t
(** Of the stage with this name, what it is given.
    @raise Refused.Refused *)

val replaces : t -> bool
(** Whether the documents take the place of all that are there, as those of [$out] do. *)

(** What the collection it writes to has, and has to do. *)
type target = {
  indexes : Key.spec list;  (** the one of [_id] need not be among them *)
  insert : Bson.t -> unit;
  update : Bson.t -> (Bson.t -> Bson.t) -> bool;  (** changes the document that matches a selector; whether there is one *)
  clear : unit -> unit;
}

val write : t -> target -> Bson.t list -> unit
(** Is to be part of a transaction: a document can be refused after others were written. *)
