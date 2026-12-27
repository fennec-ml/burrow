(** How often each index was used, for [$indexStats], and how often none of them was.

    {[
      List.iter (Index_uses.note uses ~tailable:false) (Effort.looks effort);
      Index_uses.of_ uses ~collection:(Engine.uuid c) "age_1" (* { ops = 1; since = … } *)
    ]}

    It is counted here, after a command, and not in the engine: there many domains can read at a time, and a number that all of them
    change would be passed from one to the other with each query. So only what comes over this endpoint counts. *)

open Burrow

type use = private { mutable ops : int; since : float }
type scans = private { mutable total : int; mutable tails : int  (** those among them that wait for more *) }
type t

val none : since:float -> t
(** The server's start: an index that was there already is counted from then on. *)

val note : t -> tailable:bool -> Effort.look -> unit

val made : t -> collection:string -> string -> unit
(** This index is new in the collection with this {!Engine.uuid}, and what was counted for another one of the name is over. *)

val gone : t -> collection:string -> unit
(** With the collection. *)

val of_ : t -> collection:string -> string -> use

val none_of_them : t -> collection:string -> scans
(** How often the whole collection was read. *)
