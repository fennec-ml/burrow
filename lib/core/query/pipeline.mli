(** Pipelines that have been read: what is known of each stage, and the order in which they run best.

    {[
      let twice =
        Pipeline.{ name = "$set"; spec; kind = Change None; reads = Some [ "n" ]; fate = (function "n" -> Goes | _ -> Stays); flow = (fun _ -> Flow.map twice) }
      in
      Pipeline.arrange [ twice; Pipeline.matching [ Bson.doc [ ("city", Bson.str "Bonn") ] ] ]
      (* the condition goes first, for [twice] does not touch the city *)
    ]} *)

type host = {
  run : vars:Vars.t -> string -> ?asked:string list -> Bson.t list -> t -> Flow.sink -> unit;
      (** All documents of another collection that meet these conditions go through these stages, and into the sink. The variables have the
          values of now. If only some paths of what comes out are [asked] for, the rest need not be there. *)
  by_value : vars:Vars.t -> string -> at:string -> ?asked:string list -> Bson.t list -> by_value option;
      (** For many that each look for the documents that have some value there, and meet these conditions; or [None] if each has to ask alone. *)
  indexes : string -> Key.spec list;  (** those of another collection *)
  view : string -> Bson.t list;  (** the stages by which another one is a view, down to a collection that is none *)
  pace : (unit -> unit) option;  (** called for each document that a stage gives *)
}
(** What a pipeline needs of who runs it. *)

and by_value = {
  at_once : unit -> int;  (** how many may ask the next time *)
  find : Bson.t list list -> Bson.t list option list;
      (** what each of them finds that looks for these values, as if it had asked alone; or [None], and then it has to *)
}

and kind =
  | Near of (host -> asked:Bson.t list -> Bson.t)
      (** The documents from near to far, always as the first stage. Who has them can find them by this condition, to which [asked] are the
          conditions of a [$match] on what the stage says of the distance. *)
  | Match of { conditions : Bson.t list; asks : Matcher.t }  (** all of these have to hold, and here is what asks them *)
  | Sort of (int option -> Flow.stage)  (** given how many documents are wanted, if that is known *)
  | Ordering  (** brings the documents into an order of its own, whatever the one before was *)
  | Skip of int
  | Limit of int
  | Change of Stage.how option  (** makes one document of each, and so does a [Join]. [None]: in a way of its own. *)
  | Join of { at : string; flow : asked:string list option -> host -> Flow.stage }
      (** puts documents of another collection at a path, and is given which paths in them the stages behind it ask for *)
  | Union of { flow : asked:string list option -> host -> Flow.stage; meeting : (Bson.t list -> stage) option }
      (** lets others follow, or only those that meet these conditions, if that can be asked of them *)
  | Sample of int  (** so many by chance *)
  | Unwind of Stage.unwinding  (** makes one of each element of an array *)
  | Group of Group.t
  | Facet of (string * t) list  (** makes one document of what comes out of each of these *)
  | Other

and stage = {
  name : string;
  spec : Bson.t;
  kind : kind;
  reads : string list option;  (** the paths that it asks for, see {!Expr.paths}; [None] for the whole document *)
  fate : string -> Projection.fate;  (** what becomes of a field, or of what is inside of one, see {!Projection.val-fate} *)
  flow : host -> Flow.stage;
}
(** @canonical Burrow_core.Query.Aggregate.stage *)

and t = stage list

val everything : Bson.t
(** The selector and the order of a find that asks for nothing: [{}]. *)

val conditions : Bson.t -> Bson.t list
(** The parts of a selector that all have to hold. *)

val together : Bson.t list -> Bson.t
(** One selector of several. *)

val matching : ?vars:Vars.t -> Bson.t list -> stage
(** A [$match] of these conditions. *)

val inside : Bson.t -> (string option * Bson.t list) list
(** The pipelines within a stage, each with the collection that it reads, if it is said to read one. *)

val others : Bson.t list -> string list
(** The collections that stages read besides the one they begin with. *)

val are_steady : host -> Bson.t list -> bool
(** Whether these stages give the same each time, with all that they read. *)

val put : ?changes:string list -> string list -> string -> Projection.fate
(** What becomes of a field where a stage puts something at these paths, and [changes] what is at those. *)

val arrange : ?vars:Vars.t -> stage list -> t
(** What leaves documents away goes before what works on them:
    - [$skip] and [$limit] go before what makes one document of each,
    - [$sort] before [$lookup] and [$unwind], if they leave its fields alone, and in place of another one right before it,
    - each condition of a [$match] before all of these and [$sort], if they leave alone what it reads, which can be a part of a field: [{"user.name": "ada"}]
      goes before [{$unset: "user.mail"}],
    - and before a stage that only gives a field another name: behind [{$project: {shop: "$shopId"}}], and behind a [$group] by ["$shopId"], what is asked
      of [shop], or of [_id], is asked of [shopId],
    - and into a [$unionWith], for those that follow. Before a [$redact] it is asked as well what is only true of what is left of a document if it is true of
      the whole.

    A [$sort] goes if only a [$group] comes behind it that gives the same in any order, or that asks for the first or the last ones of a group: these are
    asked for as a [$top] and a [$bottom] are.

    MongoDB does the same, and it shows in more than the time: no stage fails for a document that nobody wants. *)

val flow : t -> host -> Flow.stage
(** An order with a limit behind it keeps no more than twice as many documents. *)

(** {2 For who has the documents} *)

type find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

val split : host -> ?conditions:Bson.t list -> t -> find * t
(** The first stages as a find, and the others.
    @param conditions what the documents have to meet before anything else *)

val meeting : vars:Vars.t -> Bson.t list -> t -> t
(** The stages, for the documents that meet these conditions. *)

val over : host -> (unit -> Bson.t Seq.t) -> vars:Vars.t -> ?asked:string list -> Bson.t list -> t -> Flow.sink -> unit
(** What {!host.run} does, with documents that are at hand. *)

val among : (string -> Bson.t Seq.t) -> host
(** Who has these documents in the collection of a name, and no indexes. *)

val nobody : host
(** Who has no other collections. *)

val paths : ?asked:string list -> t -> string list option
(** What it asks for, as {!Expr.paths} says it; [None] for the whole document.
    @param asked what somebody asks for of what comes out, if it is not all of it *)
