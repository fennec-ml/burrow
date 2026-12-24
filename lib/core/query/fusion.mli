(** [$rankFusion] and [$scoreFusion]: one list of what several pipelines have found, with the best first.

    Each pipeline puts the documents of one collection into an order, or gives them scores, and none of them changes a document. What they say of the same
    document becomes one score, which lies beside it from then on, see {!Scored}.

    {[
      let by order = Bson.Array [ Bson.doc [ ("$sort", order) ]; Bson.doc [ ("$limit", Bson.int 100) ] ] in
      let both = Bson.doc [ ("cheap", by (Bson.doc [ ("price", Bson.int 1) ])); ("liked", by (Bson.doc [ ("stars", Bson.int (-1)) ])) ] in
      Query.Aggregate.compile [ Bson.doc [ ("$rankFusion", Bson.doc [ ("input", Bson.doc [ ("pipelines", both) ]) ]) ] ]
    ]} *)

(** Where such a stage stands. *)
type context = {
  vars : Vars.t;
  from : string;  (** the name by which a {!Pipeline.host} knows the collection *)
  compile : first:bool -> asked:Bson.t -> Bson.t list -> Pipeline.t * (string * Vars.known) list;
      (** reads one of the pipelines, and says what is known behind it, where this is [asked]. The first takes the documents that come to the stage, and the
          others those of the collection. *)
}

val stages : context -> string -> Bson.t -> Pipeline.t
(** What the stage of this name does, but for the order at the end: the stages of the first pipeline, and one that runs the others and brings all together.
    @raise Refused.Refused *)

val names : first:int -> Bson.t list -> (string * Bson.t) list
(** Of all stages of a pipeline what {!Stage.of_spec} says. If there is one of these two among them, it has to be the one with this number, and what it is given
    has to have the right shape: so far MongoDB looks before it reads any stage.
    @raise Refused.Refused *)

val is_one : Bson.t -> bool
(** Whether a stage is one of these two. *)

val is_in : Bson.t list -> bool
(** Whether one of these stages is one, or has one within it that reads the same collection. *)

val at_hand : Pipeline.host -> Bson.t Seq.t -> Pipeline.host * Bson.t Seq.t
(** For documents that are of no collection: a host who has them under the empty name, and they themselves, which can now be read more than once. *)

val check_measured : own:bool -> is_measured:(string -> bool) -> Bson.t list -> unit
(** MongoDB has them for no time series.
    @param own whether these stages read one
    @param is_measured whether that is the name of one
    @raise Refused.Refused *)
