(** A collection, or a view of one, and stages over it: what [aggregate] reads, and whatever reads a view.

    {[
      let adults = Staged.make ask (e, adults) ~vars ?hint (Query.Aggregate.of_find ~limit:10 selector) in
      Batches.first ask ~ns ~docs (Staged.cursor ask e adults)
    ]} *)

open Burrow

type t = private {
  ns : string;  (** the name of what the client asks *)
  of_ : Engine.collection;  (** what the client asks *)
  base : Engine.collection;  (** the one below, which is never a view *)
  view : Bson.t list;  (** the stages by which the first is made of the second *)
  raw : bool;  (** it is a time series, and its buckets are read as a [mongod] has them, and not the measurements *)
  stages : Bson.t list;  (** those of the client *)
  vars : Query.Vars.t;  (** what they are read with *)
  sort : Bson.t option;  (** [{$natural: -1}], for documents that no stage begins to sort *)
  hint : string option;  (** the index that the client wants *)
}

val is_made : Ask.t -> Engine.collection -> bool
(** Whether what the client asks for does not lie in the collection as it is: of a view, or of a time series with [rawData]. *)

val make : Ask.t -> Engine.t * Engine.collection -> vars:Query.Vars.t -> ?hint:Bson.t -> ?sort:Bson.t -> Bson.t list -> t
(** @param vars those of the view, not of the collection below it, see {!Ask.vars}
    @param sort in which order the collection is read
    @raise Query.Refused.Refused if there is no such index *)

val compile : Ask.t -> t -> Query.Aggregate.t

val is_apart : t -> bool
(** Whether the engine does not read this by itself: the buckets of a time series, or a view of what a server knows of a collection. *)

val for_engine : t -> Engine.collection * Bson.t list
(** What {!Burrow.Engine.val-aggregate} is given for it. *)

val needed : Query.Aggregate.t -> Bson.t
(** The projection that leaves what these stages ask for. *)

val cursor : Ask.t -> Engine.t -> t -> Cursors.source
(** Which reads only what is asked for, if the stages take one document after the other. *)

val all : Ask.t -> Engine.t -> t -> Bson.t list
(** At once. *)

val read : Ask.t -> Engine.t -> t -> Bson.t Seq.t
(** One part after the other when it is asked for, if the stages take one document after the other. In between others can write. *)

val results : Ask.t -> Engine.t -> t -> Bson.t list
(** The same, and what goes wrong is refused as in {!Batches.during}. *)

val encoded : Ask.t -> Engine.t -> t -> (string list -> 'a) -> 'a
(** What this makes of them, encoded, where it can still go wrong in the same way. *)
