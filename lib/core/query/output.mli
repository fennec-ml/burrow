(** [$out] and [$merge], the last stage of a pipeline that writes what comes out into a collection.

    {[
      match (Query.Output.read "$merge" (Bson.doc [ ("into", Bson.str "totals"); ("whenMatched", Bson.str "replace") ])).how with
      | Merged merging -> Query.Output.merge_into target merging docs
      | Anew -> replace_all docs
    ]} *)

type merging
(** What becomes of a document if there is one like it already, and what if there is none. *)

type t = private { db : string option; into : string; how : how }

and how =
  | Anew  (** [$out]: these documents are all that the collection has from then on *)
  | Merged of merging

val read : ?vars:Expr.vars -> string -> Bson.t -> t
(** Of the stage with this name, what it is given.
    @raise Refused.Refused *)

(** What the collection that is merged into has, and has to do. *)
type target = {
  indexes : Key.spec list;  (** the one of [_id] need not be among them *)
  insert : Bson.t -> unit;
  update : Bson.t -> Modifier.t Lazy.t option -> bool;  (** changes the document that matches a selector, if anything; whether there is one *)
}

val merge_into : target -> merging -> Bson.t list -> unit
(** Is to be part of a transaction: a document can be refused after others were written. *)
