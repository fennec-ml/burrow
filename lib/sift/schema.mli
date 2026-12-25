(** The part of a type that the database itself can enforce, as a [$jsonSchema]: against whoever writes to it without the type. Checks that are functions of
    yours stay with your program. Fields that the type does not know are let through, so that older documents can still be changed.

    {[ Burrow_db.ensure_validator orders (Some (Schema.validator Order.codec)) ]}

    {!Typed.Make.open_} does that. *)

val validator : _ Sift.t -> Bson.t
(** [{$jsonSchema: …}] *)

val of_view : Sift.view -> Bson.t
(** What stands in it. *)
