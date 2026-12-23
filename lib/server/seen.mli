(** What is seen of a command while it is done, for those who are told about it afterwards: the profiler, the log of what was slow, and
    the counts of how often each index is used. *)

open Burrow

type statement = {
  index : int;  (** which one of the command *)
  effort : Effort.t;
  seconds : float;
  result : (Retries.result, Answer.error) result;
}

type t

val start : ?stages:bool -> each:bool -> unit -> t
(** @param stages see {!Effort.make}
    @param each every statement of an [update] or a [delete] is to be told of by itself *)

val goes_on : t -> Bson.t -> unit
(** It reads more of what this command began to read. *)

val origin : t -> Bson.t option

val effort : t -> Effort.t
(** Of the whole command, or of the statement that is being done. *)

val efforts : t -> Effort.t list

val statement : t -> int -> (unit -> (Retries.result, Answer.error) result) -> (Retries.result, Answer.error) result
(** Does one that has this place in the command. One that is done again, for others were faster, counts once. *)

val statements : t -> statement list
(** In their order. *)

type misfit = {
  index : int;  (** of the statement *)
  ns : string;
  document : Bson.t;
  rule : Bson.t;  (** that it does not fit *)
  collation : Query.Collation.t option;  (** of the collection *)
  taken : bool;  (** nevertheless *)
}

val misfit : t -> misfit -> unit
(** Of a collection that wants to have this told, see {!Burrow.Validation.is_told}. *)

val misfits : t -> misfit list

val no_misfits : t -> int -> unit
(** This statement begins, perhaps for the second time. *)
