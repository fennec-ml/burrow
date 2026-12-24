(** What a command looks for first, which is what an index can help with. [explain] and the profiler read it from the command itself.

    {[
      let asked = Asked.of_command ask in
      Stages.summary (Asked.stages asked (Asked.plan ask asked))
    ]} *)

open Burrow

type purpose =
  | Find
  | Count
  | Distinct of string  (** the values of this field *)
  | Change of { change : Stages.change; returns : bool  (** the document comes out, as with [findAndModify] *) }

type t = {
  purpose : purpose;
  base : (Engine.t * Engine.collection) option;  (** where it looks: below all views, and [None] if there is no such collection *)
  looks_for : Stages.asked;
  selector : Bson.t;  (** with what the index asks that was named *)
  staged : Staged.t option;  (** if it is done as a pipeline: an [aggregate], and whatever reads a view *)
  near : bool;  (** a pipeline that begins with [$geoNear], which is a search in an order of its own *)
  rest : Bson.t list;  (** the stages behind *)
  output : Bson.t option;  (** the last one, if it writes what comes out *)
  single : Query.Grouping.single option;  (** if one document of each group is enough for what is done with them *)
  wanted : Query.Calculation.wanted option;  (** if it can be calculated where they lie *)
  facets : Query.Aggregate.facets option;  (** if they are for the parts of a [$facet] *)
}

val of_command : Ask.t -> t
(** Of a [find], [count], [distinct], [aggregate] or [findAndModify].
    @raise Query.Refused.Refused if there is something wrong with it *)

val of_statement : Ask.t -> Bson.t -> t
(** Of one of an [update], or of a [delete], which has no ["u"]. *)

val writes : Bson.t -> bool
(** Whether a stage writes what comes out. *)

val plan : Ask.t -> t -> Stages.plan option

val in_full : t -> Stages.plan option -> t
(** With all that a [$text] can be given, as the index has it that this plan reads. *)

val stages : t -> ?work:Stages.work -> Stages.plan option -> Stages.t
(** As MongoDB would say it. *)
