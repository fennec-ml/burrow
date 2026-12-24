(** What comes behind a [$group], as far as C can do it with the groups that it has found: conditions, an order and the first of it, how many there are,
    and groups of them. They become documents only for a stage that needs them, or in the end. *)

open Query

(** What the stages that are left are done with: documents, or in batches those that the groups have become, which are gone when the next batch comes. *)
type found = Made of Bson.t Seq.t | Written of Raw.t list Seq.t

val decoded : ?only:string list -> Raw.t list Seq.t -> Bson.t Seq.t
(** One after the other, and as much of each as {!Raw.decode} makes of it. *)

val go_on :
  ?few:int ->
  hold:((unit -> unit) -> unit -> unit) ->
  pace:(unit -> unit) ->
  vars:Vars.t ->
  Calculate.t ->
  close:(unit -> unit) ->
  Aggregate.t ->
  give:(Aggregate.t -> found -> 'a) ->
  'a
(** [give] gets the stages that are left with the documents that come to them, which are there no longer than it runs.
    @param few with no more groups than that all is left to it, for then it is as fast (16)
    @param hold what is to be done when the transaction ends, if that has not been done before
    @param close ends the calculation that is given, and is called as soon as nobody needs its groups *)
