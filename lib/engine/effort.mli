(** What was read to answer: for [explain], a profiler, or who counts how often an index is used. An operation that is not given one
    counts nothing.

    {[
      let effort = Effort.make () in
      let adults = Engine.find db ~effort people (Bson.doc [ ("age", Bson.doc [ ("$gte", Bson.int 18) ]) ]) in
      Effort.documents effort (* as many as there are adults, if there is an index on the age *)
    ]} *)

type look = private {
  collection : string;
  uuid : string;  (** of the collection, see {!Engine.uuid} *)
  plan : Query.Plan.about Query.Plan.t;
  mutable times : int;  (** a pipeline can look for one thing after the other in the same way *)
  passed : int array;  (** for each run of the plan, scan by scan, or for the nearest, or as {!Query.Text_index.type-lookup} has it: how many entries of the index were read, or records *)
  mutable documents : int;  (** how many were looked at *)
  mutable matched : int;  (** how many of them were what is looked for, before a sort, a skip and a limit *)
}

type t

val make : ?stages:bool -> unit -> t
(** @param stages the documents that go through each stage of a pipeline are to be counted as well, which takes a moment for each *)

val looks : t -> look list
(** In the order in which they began: what a command itself looks for is the first. *)

val alike : Query.Plan.about Query.Plan.t -> Query.Plan.about Query.Plan.t -> bool
(** Whether what is looked for by these is looked for in the same way, and counted as one. *)

val places : _ Query.Plan.t -> int
(** How many numbers {!passed} has for this plan. *)

val keys_of : look -> int
(** How many entries of indexes were read, that of the [_id] among them. *)

val keys : t -> int
(** In all. *)

val documents : t -> int

val stages : t -> (Bson.t * int) list
(** The stages behind what a pipeline looks for, as they were run, and how many documents came to each. *)

val written : t -> int
(** How many documents were written or removed. *)

val entered : t -> int
(** How many entries were written into indexes for that. *)

val left : t -> int
(** How many went from them. *)

(**/**)

(** {2 For who does the work} *)

val look : t -> uuid:string -> string -> Query.Plan.about Query.Plan.t -> look
(** One that begins, in this collection. The same as before if that is done in the same way. *)

val instead : t -> look -> Query.Plan.about Query.Plan.t -> look
(** This one is given up, and another way has to do. What it took still counts. *)

val again : look -> int -> unit
(** So many more times. *)

val read : look -> int array -> documents:int -> unit
(** So many more were [passed], and so many documents were looked at. *)

val fetched : t -> int -> unit
(** So many documents that were found before. *)

val matched : look -> int -> unit
(** So many documents were what is looked for. *)

val counts_stages : t -> bool

val through : t -> Query.Aggregate.t -> Query.Aggregate.t
(** The pipeline that is to be run in the place of this one. *)

val together : t -> int list -> unit
(** So many documents came to each of the first stages, which were done all at once, without going through that pipeline. *)

val write : t -> entered:int -> left:int -> unit
