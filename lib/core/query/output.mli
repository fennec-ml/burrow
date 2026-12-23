(** [$out] and [$merge], the last stage of a pipeline that writes what comes out into a collection.

    {[
      match (Query.Output.read "$merge" (Bson.doc [ ("into", Bson.str "totals"); ("whenMatched", Bson.str "replace") ])).how with
      | Merged merging -> Query.Output.(write (merge_into target merging) docs)
      | Anew _ -> replace_all docs
    ]} *)

type merging
(** What becomes of a document if there is one like it already, and what if there is none. *)

type t = private { db : string option; into : string; how : how }
(** @canonical Burrow_core.Query.Output.t *)

and how =
  | Anew of Bson.t option
      (** [$out]: these documents are all that the collection has from then on, which may have to be a time series with these options *)
  | Merged of merging

val read : ?vars:Vars.t -> string -> Bson.t -> t
(** Of the stage with this name, what it is given.
    @raise Refused.Refused *)

(** What the collection that is merged into has, and has to do. *)
type target = {
  collation : Collation.t option;  (** its default one, which its [_id]s go by *)
  indexes : Key.spec list;  (** the one of [_id] need not be among them *)
  insert : Bson.t -> unit;
  update : Matcher.t -> Modifier.t Lazy.t option -> bool;  (** changes the document that matches, if anything; whether there is one *)
}

type writing = Flow.sink
(** Takes the documents while they come, see {!Aggregate.val-run}. It is to be part of a transaction: one can be refused after others were
    written. *)

val merge_into : target -> merging -> writing
(** @raise Refused.Refused if the target has no index that this needs *)

val write : writing -> Bson.t list -> unit
(** Those that are all there: a pipeline that reads what it writes has to come to its end first. *)
