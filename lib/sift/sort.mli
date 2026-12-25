(** An order, over the fields of a type.

    {[
      let _ = Db.find orders ~sort:Order.([%sort total desc, item]) ()
      let _ = Db.find orders ~sort:Sort.(by [ desc Order.Fields.total; asc Order.Fields.item ]) ()
    ]}

    The second line is what the first one stands for. *)

type t

val asc : _ Sift.field -> t
val desc : _ Sift.field -> t

val by : t list -> t
(** By the first one, and what is the same there by the next. *)

val raw : Bson.t -> t
(** As the database takes it, for [{score: {$meta: "textScore"}}].
    Raises [Invalid_argument] for what is no document. *)

val to_bson : t -> Bson.t
