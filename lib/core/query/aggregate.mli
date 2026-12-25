(** Pipelines.

    {[
      let by_city =
        Query.Aggregate.compile
          [ Bson.doc [ ("$match", Bson.doc [ ("active", Bson.bool true) ]) ]; Bson.doc [ ("$sortByCount", Bson.str "$city") ] ]
      in
      Query.Aggregate.run by_city (List.to_seq people)
    ]}

    Every stage of MongoDB's that works on documents is here. They flow through one at a time where a stage allows it, so that
    nothing holds all of them that need not, and a [$limit] ends the reading. *)

type t

val compile : ?vars:Vars.t -> ?indexes:Key.spec list -> ?from:string -> ?view:Bson.t list -> ?behind:bool -> ?wanted:string list -> Bson.t list ->
  t
(** Reads all the stages, checks that each stands where it may, and arranges them so that documents that nobody wants are left out as soon as
    they can be, as MongoDB does it. What comes of it can be run as often as one likes, by several fibers and domains at the same time too.
    @param indexes those of the collection, one of which tells [$geoNear] the field
    @param from the name by which a {!host} knows the collection, if there is one: a [$rankFusion] reads it once for each of its pipelines
    @param view stages that go before these, if that is a view
    @param behind the documents come from a stage before these, as from a [$documents], so that none of them is the first one
    @param wanted what others ask for beside the documents that come out
    @raise Refused.Refused *)

type stage = Pipeline.stage
(** One that has been read, see {!part}. *)

(** Who finds others for many at once. *)
type by_value = Pipeline.by_value = {
  at_once : unit -> int;  (** how many may ask the next time *)
  find : Bson.t list list -> Bson.t list option list;
      (** what each of them finds that looks for these values, as if it had asked alone; or [None], and then it has to *)
}

(** What a pipeline needs of who runs it. *)
type host = Pipeline.host = {
  run : vars:Vars.t -> string -> ?asked:string list -> Bson.t list -> stage list -> Output.writing -> unit;
      (** What [$lookup] and its like do with another collection: all documents of it that meet these conditions go through these stages, which are
          a {!part} of the pipeline, and into the sink. The variables have the values of now. If only some fields of what comes out are [asked]
          for, others need not be there. *)
  by_value : vars:Vars.t -> string -> at:string -> ?asked:string list -> Bson.t list -> by_value option;
      (** The same for many that each look for the documents that have some value there, and meet these conditions; or [None] if each has to ask alone. *)
  indexes : string -> Key.spec list;  (** those of another collection *)
  view : string -> Bson.t list;  (** the stages by which another one is a view, down to a collection that is none *)
  pace : (unit -> unit) option;  (** called for each document that a stage gives, by who wants to end what takes too long, or let others go on *)
}

val nobody : host
(** Who has no other collections. *)

val among : (string -> Bson.t Seq.t) -> host
(** Who has these documents in the collection of a name, and no indexes. *)

val run : ?most:int -> ?host:host -> ?into:Output.writing -> t -> Bson.t Seq.t -> Bson.t list
(** All that comes out, but for what {!output} says of it.
    @param most more documents than that are refused (292)
    @param host {!nobody} unless given
    @param into takes what comes out, one document after the other, so that nothing is in the list
    @raise Refused.Refused where MongoDB fails on a document *)

val inside : Bson.t -> (string option * Bson.t list) list
(** The pipelines within a stage, each with the collection that it reads, if it is said to read one. *)

val others : Bson.t list -> string list
(** The collections that stages read besides the one they begin with. *)

val documents : ?vars:Vars.t -> Bson.t -> Bson.t Seq.t
(** What [$documents] gives, which stands in the place of a collection: the stages after it are {!val-run} over them.
    @raise Refused.Refused if that is not an array of documents *)

val output : t -> Output.t option
(** Of a last stage [$out] or [$merge]. *)

(** {2 For a storage engine} *)

type find = Pipeline.find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

val split : ?host:host -> ?conditions:Bson.t list -> t -> find * t
(** The first stages as a find that an index can answer, and the others.
    @param conditions what the documents have to meet before anything else *)

val part : ?asked:string list -> ?after:t * Bson.t list -> vars:Vars.t -> stage list -> t
(** The stages that a {!host} is given to run.
    @param after the pipeline of a view, and the conditions for what comes out of it
    @param vars what {!Vars.t.meta} has of {!Scored.of_records} somebody asks for *)

val counting : t -> ((int -> Bson.t list) * t) option
(** If the first stage asks for no more than how many documents there are: what it makes of their number, and the stages behind it. *)

val of_find : ?sort:Bson.t -> ?skip:int -> ?limit:int -> ?fields:Bson.t -> Bson.t -> Bson.t list
(** The stages that do the same as a find with this selector. An order as [{$natural: 1}] is none that a stage could make. *)

val scored : t -> bool
(** Whether something asks for the score of the [$text] that it begins with: then the documents are to come to {!val-run} with it, see {!Scored}. *)

val beside : t -> string list
(** Which of {!Scored.of_records} the documents are to come with, for as much of it as the [vars] said to be known. *)

val is_empty : t -> bool
(** Whether documents come out as they go in. *)

val copied : t -> Projection.t option
(** What does all that there is to do, if that is to copy some of what is in each document. *)

val is_near : t -> bool
(** Whether it begins with a [$geoNear]. *)

val is_by_text : t -> bool
(** Whether it begins with a [$text]. *)

val check_measurements : is_measured:(string -> bool) -> t -> unit
(** Of a time series, see {!Nearby.check_measurements}. *)

val paths : t -> string list option
(** What it asks for, as {!Expr.paths} says it; [None] for the whole document. *)

val fields : t -> string list option
(** The top-level fields among it. *)

val grouping : t -> (stage list * Grouping.t * t) option
(** If there is a [$group] or a [$count] that can be done where the documents lie, and nothing before it but stages that let a document through or make
    another one of it: these, the group, and the stages after it. *)

val condition : t -> Matcher.t option
(** If all it does is to leave out those that do not match. *)

val apart : t -> (Bson.t * t) list option
(** Its stages, each with what was asked for and as a pipeline of its own; [None] if there is more to do than what they say. *)

val looked_for : Path.t -> Bson.t -> Bson.t list
(** The values by which a [$lookup] with this [localField] finds others for a document. *)

val who_has : string -> Bson.t list -> Bson.t
(** The selector for these others, with one of the values at this [foreignField]. *)

val single : t -> Sorter.t -> (Grouping.single * [ `First | `Last ]) option
(** If it begins with a [$group] for which one document of each group does, given the order in which all come to it: see {!Grouping.val-single}. *)

(** {3 The parts of a [$facet]}

    Each asks something else of the same documents, and often one that an index knows. *)

type facets = {
  parts : (string * t) list;  (** each as a pipeline of its own, for the documents that come to the first stage *)
  some : bool list -> t;
      (** those of them for which it is true as one pipeline, which gives one document: in its fields, in their order, are the arrays of what they have found *)
  behind : t;  (** what is to be done with the one document that {!of_facets} makes *)
  steady : bool;  (** whoever asks for these documents again gets the same ones: there is no [$sampleRate] among the conditions, say *)
}

val facets : vars:Vars.t -> find:find -> t -> facets option
(** If a [$facet] comes first, or behind stages that let a document through or make another one of it.
    @param find what brings the documents to the first stage *)

val of_facets : (string * Bson.t list) list -> Bson.t
(** What a [$facet] gives if its parts have found this. *)

val up_to_facet : t -> t
(** What is in front of it, and how many documents come out of that. *)

val start : ?host:host -> t -> (Bson.t -> bool) * (unit -> Bson.t list)
(** {!val-run} for who has the documents one after the other: what takes one, and says whether it wants more of them, and what has come out once all are
    there. *)

val sampled : t -> (int * t) option
(** What begins with a [$sample] of so many, and what comes behind it: for who can find some by chance without a look at all of them. *)

val minds_order : sorted:bool -> t -> bool
(** Whether something else can come out if the documents come in another order.
    @param sorted
      if somebody has asked for the one in which they come. Then a group shows the first of several spellings that are the same under a collation, and else
      any of them. *)

val counted : t -> (Bson.t * int ref) list * t
(** The same, and its stages as they were arranged, each with how many documents came to it. *)

val goes_one_by_one : t -> bool
(** Whether each document goes its own way, so that some of them can go through now and others later. *)
