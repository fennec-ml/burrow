(** Values as MongoDB's extended JSON, in documents that have only what JSON has: [{$serializeEJSON: {input: "$at"}}] is
    [{$date: "2026-03-04T05:06:07.089Z"}], and [$deserializeEJSON] makes the date of it again. With [$toString] and [$toObject] that is text.

    {!Ejson} is the same for programs, and reads more. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$serializeEJSON"]. *)
