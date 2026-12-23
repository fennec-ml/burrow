(** A collection, or a view of one, and stages over it: what [aggregate] reads, and whatever reads a view.

    {[
      let adults = Staged.make ask (e, adults) ?hint (Aggregate.of_find ~limit:10 selector) in
      Batches.first ask ~ns ~docs (Staged.cursor ask e adults)
    ]} *)

open Burrow

type t = private {
  base : Engine.collection;  (** never a view *)
  stages : Bson.t list;  (** those of the views as well *)
  sort : Bson.t option;  (** [{$natural: -1}], for documents that no stage begins to sort *)
  hint : string option;  (** the index that the client wants *)
}

val make : Ask.t -> Engine.t * Engine.collection -> ?hint:Bson.t -> ?sort:Bson.t -> Bson.t list -> t
(** @param sort in which order the collection is read
    @raise Query.Refused.Refused if there is no such index *)

val compile : Ask.t -> ?vars:Query.Expr.vars -> t -> Query.Aggregate.t

val needed : Query.Aggregate.t -> Bson.t
(** The projection that leaves what these stages ask for. *)

val cursor : Ask.t -> Engine.t -> ?vars:Query.Expr.vars -> t -> Cursors.source
(** Which reads only what is asked for, if the stages take one document after the other. *)

val all : Ask.t -> Engine.t -> ?tx:Engine.session -> ?vars:Query.Expr.vars -> ?stages:Bson.t list -> t -> Bson.t list
(** At once, or what comes out is written by the last stage.
    @param tx if it is not that of the command
    @param stages if they are not all of its own *)
