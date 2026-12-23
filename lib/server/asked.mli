(** What a command looks for first, which is what an index can help with. [explain] and the profiler read it from the command itself.

    {[
      let asked = Asked.of_command ask in
      Stages.find asked.looks_for (Asked.plan ask asked)
    ]} *)

open Burrow

type t = {
  base : (Engine.t * Engine.collection) option;  (** where it looks: below all views, and [None] if there is no such collection *)
  looks_for : Stages.asked;
  selector : Bson.t;  (** with what the index asks that was named *)
  staged : Staged.t option;  (** if it is done as a pipeline: an [aggregate], and whatever reads a view *)
  near : bool;  (** a pipeline that begins with [$geoNear], which is a search in an order of its own *)
  rest : Bson.t list;  (** the stages behind *)
  output : Bson.t option;  (** the last one, if it writes what comes out *)
}

val of_command : Ask.t -> t
(** Of a [find], [count], [distinct], [aggregate] or [findAndModify].
    @raise Query.Refused.Refused if there is something wrong with it *)

val of_statement : Ask.t -> Bson.t -> t
(** Of one of an [update] or a [delete]. *)

val writes : Bson.t -> bool
(** Whether a stage writes what comes out. *)

val is_multi : Bson.t -> bool
(** Whether such a statement is about all that match. *)

val plan : Ask.t -> t -> Stages.plan option
