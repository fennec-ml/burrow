(** [$out] and [$merge], the last stage of a pipeline that writes what comes out into a collection.

    {[
      let totals = Query.Output.read "$merge" (Bson.doc [ ("into", Bson.str "totals"); ("whenMatched", Bson.str "replace") ]) in
      Query.Output.write totals target docs
    ]} *)

type t = private { db : string option; into : string; how : how }

and how
(** For {!write}. *)

val read : ?vars:Vars.t -> string -> Bson.t -> t
(** Of the stage with this name, what it is given.
    @raise Refused.Refused *)

(** What the collection it writes to has, and has to do. *)
type target = {
  collation : Collation.t option;  (** its default one, which its [_id]s go by *)
  indexes : Key.spec list;  (** the one of [_id] need not be among them *)
  insert : Bson.t -> unit;
  update : Matcher.t -> (Bson.t -> Bson.t) -> bool;  (** changes the document that matches; whether there is one *)
  clear : unit -> unit;
}

val write : t -> target -> Bson.t list -> unit
(** Is to be part of a transaction: a document can be refused after others were written. *)
