(** What a statement of a transaction made up by itself, such as the [_id] of a document that came without one. If the
    statement has to be done again, it is to make up the same.

    {[
      let id = Made.value made (fun () -> Bson.Object_id (Query.Id.object_id ()))
    ]} *)

type t

val start : unit -> t
val value : t -> (unit -> Bson.t) -> Bson.t

val rewind : t -> unit
(** From now on the values come again, in their order. *)
