(** What a live query shows, and what a change of the collection means for it. Shared by the collections in memory, those on disk
    and those on a server. Nothing is read here: {!Live} does that, and tells the observers.

    {[
      let unpaid = Observer.query (Backend.query ~selector:Bson.(doc [ ("paid", bool false) ]) ()) in
      let shown = Observer.show unpaid ~remember:false (List.map (Observer.row unpaid) found) in
      let change = Observer.change unpaid shown ~id ~place:Observer.nowhere ~before:(Some was) ~after:(Some now) in
      List.iter (Observer.by_document ~added ~changed ~removed) change.moves
    ]} *)

type query = {
  selector : Query.Matcher.t;
  order : Query.Sorter.t;
  far : (Bson.t -> float) option;  (** how far a document is, if they come from near to far: with a [$near] and no other order *)
  skip : int;
  limit : int;  (** 0 for none *)
  projection : Query.Projection.t;
  collation : Query.Collation.t option;
  scored : bool;  (** the order or the projection asks how well a document answers the [$text], see {!Query.Scored} *)
  beside : string list;
      (** what else is asked for: how far a document is, and those of {!Query.Scored.of_records} that whoever finds the documents knows, see {!Query.Vars.t} *)
  tell : (Bson.t -> Bson.t) option;  (** see {!val-told} *)
}

val query :
  ?vars:Query.Vars.t ->
  ?collation:Query.Collation.t ->
  ?text:(Query.Text_index.asked -> Query.Text_index.search) ->
  ?unique:(unit -> bool) ->
  Backend.query ->
  query
(** @param collation the default one of the collection
    @param text the text index of the collection, for who asks single documents whether they match and has no other use for it
    @param unique whether no two documents have the same [_id], as is so but in a time series. It is asked only where that decides whether an order is needed.
    @raise Query.Refused.Refused *)

val plain :
  ?vars:Query.Vars.t ->
  ?collation:Query.Collation.t ->
  ?text:(Query.Text_index.asked -> Query.Text_index.search) ->
  ?unique:(unit -> bool) ->
  Backend.query ->
  query
(** The same with as much of {!Query.Vocabulary} as is there. *)

val said : Query.Collation.t option -> Backend.query -> Backend.query
(** The same, and it says its collation itself if that is the default one of the collection. *)

val matching : ?limit:int -> Query.Matcher.t -> query
(** All that match, or so many of them, in whatever order they come. *)

val wanted : query -> int
(** How many of the documents in order it needs to know at most, [max_int] for all. *)

val looks_beside : query -> bool
(** Whether anything is asked for that is no field of a document. *)

val told : query -> Bson.t -> Bson.t
(** With what can be found out from a document beside it, if the query asks for it and it is not there yet: how far it is, and its score, if the query was made
    with a text index. *)

val project : query -> Bson.t -> Bson.t
(** Without what may lie beside the document. For several, give the query once. *)

val project_changed : after:bool -> query -> Bson.t -> Bson.t
(** Of the document that the query has found and changed, as it was or as it is [after] that. Beside it lies what was {!val-told} of it when it was found.
    @raise Query.Refused.Refused if a new one is to be shown by what the old one had: [emails.$] *)

(** {2 Moves} *)

type move =
  | Added of { id : string; doc : Bson.t; fields : Bson.t  (** without the [_id] *) }
  | Changed of { id : string; was : Bson.t; now : Bson.t; set : Bson.t; cleared : string list }
  | Removed of { id : string; was : Bson.t }

(** The two ways to listen, as {!Backend.S} describes them. *)

val by_fields :
  added:(string -> Bson.t -> unit) -> changed:(string -> Bson.t -> string list -> unit) -> removed:(string -> unit) -> move -> unit

val by_document : added:(Bson.t -> unit) -> changed:(Bson.t -> Bson.t -> unit) -> removed:(Bson.t -> unit) -> move -> unit

(** How to observe how many match. *)
type counter = {
  asked : Backend.query;
  begin_with : int -> unit;  (** if it was counted how many are there, instead of a move for each *)
  move : move -> unit;
  settled : unit -> unit;  (** to be called when all of a commit is told *)
}

val counter : ?collation:Bson.t -> Bson.t -> (int -> unit) -> counter

(** {2 What it shows} *)

type row
(** A document that was found, with what the query needs to know of it. *)

val row : query -> int * Bson.t -> row
(** With the place that the document has among those that the sort finds equal, or {!nowhere}. *)

val nowhere : int
val added : row -> move

type shown

val is_window : query -> bool
(** Whether one document can push out another or let it in: with [skip] or [limit]. *)

val wide : query -> Backend.query -> Backend.query
(** What to read for {!show}, if this is asked: for a window all from the first one on and some more than it shows. When one leaves it, the next one is known
    then. Of each document it asks for the fields that are shown or sorted by, and whoever has the whole of it may as well give that. *)

val show : query -> remember:bool -> row list -> shown
(** Of what {!wide} has found. With [remember] all that is shown is kept, for who does not hear how a document was before a
    change. A window is always kept. *)

val rows : query -> shown -> row list
(** What is shown now, in the order of the query. Nothing if it is not kept. *)

val holds : shown -> Bson.t -> bool
(** Whether it is kept, shown or next to be shown. *)

val held : shown -> Bson.t list

type change = { shown : shown; moves : move list; let_go : Bson.t list  (** what was kept, and is no longer *) }

exception Read_again
(** What is shown now cannot be known from what was. *)

val change : query -> shown -> id:Bson.t -> place:int -> before:Bson.t option -> after:Bson.t option -> change
(** One document was written. [before] does not matter where what is shown is kept.
    @raise Read_again if a window has lost more than was kept behind it, or a document may be on either side of its edge, and for a [$text]
    without an index that could tell *)

val moves : query -> was:shown -> now:shown -> move list
(** What leads from one to the other. *)
