(** Pipelines that have been read: what is known of each stage, and the order in which they run best.

    {[
      let twice = { name = "$set"; spec; kind = Change; reads = Some [ "n" ]; keeps = (( <> ) "n"); flow = (fun _ -> Flow.map twice) } in
      Pipeline.arrange [ twice; Pipeline.matching [ Bson.doc [ ("city", Bson.str "Bonn") ] ] ]
      (* the condition goes first, for [twice] does not touch the city *)
    ]} *)

type host = {
  read : ?only:string list -> string -> Bson.t -> Bson.t Seq.t;
      (** the documents of another collection that match a selector, from near to far if it has a [$near]. Only these fields of theirs
          are looked at, so others need not be there. *)
  indexes : string -> Key.spec list;  (** those of another collection *)
  at_once : string -> field:string -> int;  (** with how many values of a field another collection is best asked for its documents *)
  pace : (unit -> unit) option;  (** called for each document that a stage gives *)
}
(** What a pipeline needs of who runs it. *)

type kind =
  | Near of (host -> asked:Bson.t list -> Bson.t)
      (** The documents from near to far, always as the first stage. Who has them can find them by this condition, to which [asked] are the
          conditions of a [$match] on what the stage says of the distance. *)
  | Match of Bson.t list  (** conditions, all of which have to hold *)
  | Sort of (int option -> Flow.stage)  (** given how many documents are wanted, if that is known *)
  | Ordering  (** brings the documents into an order of its own, whatever the one before was *)
  | Skip of int
  | Limit of int
  | Change  (** makes one document of each, and so does a [Join] *)
  | Join of { at : string; flow : asked:string list option -> host -> Flow.stage }
      (** puts documents of another collection at a path, and is given which of their fields the stages behind it ask for *)
  | Unwind
  | Other

type stage = {
  name : string;
  spec : Bson.t;
  kind : kind;
  reads : string list option;  (** the paths that it asks for, see {!Expr.paths}; [None] for the whole document *)
  keeps : string -> bool;  (** whether a top-level field comes out as it went in *)
  flow : host -> Flow.stage;
}

type t = stage list

val everything : Bson.t
(** The selector and the order of a find that asks for nothing: [{}]. *)

val conditions : Bson.t -> Bson.t list
(** The parts of a selector that all have to hold. *)

val together : Bson.t list -> Bson.t
(** One selector of several. *)

val matching : ?vars:Expr.vars -> Bson.t list -> stage
(** A [$match] of these conditions. *)

val arrange : ?vars:Expr.vars -> stage list -> t
(** What leaves documents away goes before what works on them:
    - [$skip] and [$limit] go before what makes one document of each,
    - [$sort] before [$lookup] and [$unwind], if they leave its fields alone, and in place of another one right before it,
    - each condition of a [$match] before all of these and [$sort], if they leave its fields alone.

    MongoDB does the same, and it shows in more than the time: no stage fails for a document that nobody wants. *)

val flow : t -> host -> Flow.stage
(** An order with a limit behind it keeps no more than twice as many documents. *)

(** {2 For who has the documents} *)

type find = { selector : Bson.t; sort : Bson.t; skip : int; limit : int option }

val split : t -> find * t
(** The first stages as a find, and the others. *)

val first : t -> (host -> Bson.t list) * t
(** What a first stage [Near] looks for, or nothing, and the others. *)

val nobody : host
(** Who has no other collections. *)

val fields : ?asked:string list -> t -> string list option
(** The top-level fields that it asks for; [None] for the whole document.
    @param asked those that somebody asks for of what comes out, if it is not all of it *)
