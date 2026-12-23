(** How something is found, stage by stage and with MongoDB's names for them: what [explain] and a profiler show.

    {[
      let stages = Stages.find asked (Some plan) in
      assert (Stages.summary stages = "IXSCAN { age: 1 }");
      Stages.planned stages (* { stage: "FETCH", inputStage: { stage: "IXSCAN", indexName: "age_1", … } } *)
    ]}

    Burrow does the same work in other steps: it reads the entries of an index and their documents together, and keeps only the keys
    for a sort. So this is the plan as MongoDB would tell it, with the indexes, the ranges and the counts as they really are. *)

open Burrow

type asked = {
  ns : string;
  kind : Kind.t;
  on_id : Query.Key.spec;  (** see {!Engine.on_id} *)
  vars : Query.Vars.t;
  selector : Bson.t;
  sort : Bson.t;
  skip : int;
  limit : int option;
  fields : Bson.t;
  hint : string option;  (** the index that was asked for *)
  min : Bson.t option;  (** and from where to where *)
  max : Bson.t option;
  scored : bool;  (** whether anything asks how well a document answers a [$text] *)
}

type plan = Query.Plan.about Query.Plan.t

type work = { looks : Effort.look list; given : int }
(** What was read, the plan that is shown among it, and how many documents came out in the end. *)

type t

(** {1 What a command does}

    Each without a plan if the collection is not there, and without the work if it was not done. *)

val find : ?work:work -> asked -> plan option -> t

val count : ?work:work -> asked -> plan option -> t
(** Those that match, or all of them, which is known without looking. *)

type change = Update of { upsert : bool } | Delete of { multi : bool }

val change : ?work:work -> ?returns:bool -> asked -> change -> plan option -> t
(** @param returns the document comes out, as with [findAndModify] *)

(** {1 As it is shown} *)

val planned : t -> Bson.t

val executed : ?named:bool -> t -> Bson.t
(** With the counts.
    @param named whether each says which collection it reads, yes if not given *)

val summary : t -> string
(** The scans in one line, as a profiler and a log have them. *)

val name : t -> string
(** Of the outermost. *)

val given : t -> int
(** How many documents come out, which are none where they are only counted or changed. *)

val examined : t -> Effort.t -> int * int
(** How many entries of indexes and documents were read in all: a [$lookup] reads other collections as well, which is not in the plan. *)

val sorts : t -> bool
(** Whether one of them puts documents in order. *)
