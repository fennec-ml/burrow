(** Values on their way from JavaScript and back.

    An integer that fits in 32 bits is an int and every other number a double, as MongoDB's driver has it, because JavaScript
    itself cannot tell 5 from 5.0. A bigint is a long. A long comes back as a number if that is exact, otherwise as a bigint.

    What has a class of its own in the [bson] package is known by the [_bsontype] of that, whichever version it is, and comes back
    as an instance of the class that was given. *)

val of_js : Js.t -> Bson.t
(** Fields that are [undefined] or a function are left out, and in an array they are null.
    @raise Refused.Refused for what is no value, and for what is nested deeper than MongoDB takes, itself inside itself too *)

val document : Js.t -> Bson.t
(** {!of_js} for what has to be a document. *)

val selector : Js.t -> Bson.t
(** Also an [_id] by itself. A field that is [undefined] is null here, so that a mistake finds nothing instead of everything, and
    so does no selector at all. *)

val part : string list option -> Js.t -> Bson.t
(** {!document} with only these fields, in this order. *)

val ordered_part : string list option -> Js.t -> Bson.t
(** With only these fields, in the order in which the document has them. *)

val to_js : big:bool -> Bson.t -> Js.t
(** New objects each time. With [big] every long is a bigint. *)

val object_of : ('a -> Js.t) -> (string * 'a) list -> Js.t

val classes : Js.t
(** The classes of what comes back, by the names in [bson]. JavaScript fills it. *)
