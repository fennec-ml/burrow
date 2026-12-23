(** How often each index was used, for [$indexStats].

    {[
      List.iter (Index_uses.note uses) (Effort.looks effort);
      Index_uses.of_ uses ~collection:(Engine.uuid c) "age_1" (* { ops = 1; since = … } *)
    ]}

    It is counted here, after a command, and not in the engine: there many domains can read at a time, and a number that all of them
    change would be passed from one to the other with each query. So only what comes over this endpoint counts. *)

open Burrow

type use = private { mutable ops : int; since : float }
type t

val none : unit -> t

val note : t -> Effort.look -> unit

val made : t -> collection:string -> string -> unit
(** This index is new in the collection with this {!Engine.uuid}, and what was counted for another one of the name is over. *)

val gone : t -> collection:string -> unit
(** With the collection. *)

val of_ : t -> collection:string -> string -> use
