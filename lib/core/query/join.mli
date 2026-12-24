(** The stages that bring in other collections: [$lookup], [$graphLookup] and [$unionWith].

    What they need is asked for in batches, so that a join without an index reads the other collection a few times and not once
    for each document. *)

type context = {
  vars : Vars.t;  (** the variables of the pipelines around this one *)
  compile : vars:Vars.t -> inside:string -> ?from:string -> Bson.t list -> Pipeline.t;
      (** a pipeline inside of the stage of this name, that reads this collection *)
}

val documents : ?vars:Vars.t -> Bson.t -> unit -> Bson.t Seq.t
(** The value of [$documents], which can be another one for each value of the variables. *)

val wanted : Path.t -> Bson.t -> Bson.t list
(** The values by which a [$lookup] finds others for a document, which has them at its [localField]. *)

val who_has : string -> Bson.t list -> Bson.t
(** The selector for those that have one of these values at its [foreignField]. *)

val lookup : context -> Bson.t -> asked:string list option -> Pipeline.host -> Flow.stage
val graph : context -> Bson.t -> asked:string list option -> Pipeline.host -> Flow.stage
(** [asked]: the only fields of the documents they find that anybody asks for. *)

val union : context -> Bson.t -> asked:string list option -> Pipeline.host -> Flow.stage
