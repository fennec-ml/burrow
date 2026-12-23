(** What a pipeline writes into a collection with its last stage, [$out] or [$merge], and what is said of it if that cannot be done.

    {[
      Written.by there ~ns:"shop.orders" stage output (fun engine tx -> Engine.aggregate engine ~tx orders stages)
    ]} *)

open Burrow

val by : Ask.t -> ns:string -> Bson.t -> Query.Output.t -> (Engine.t -> Engine.session -> 'a) -> unit
(** [by there ~ns stage output f] has [f] write as [stage] says, all or nothing, into the database that [there] asks for. [ns] is the
    collection that is read. *)
