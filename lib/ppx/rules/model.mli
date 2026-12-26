(** [[@@deriving model]]: [module Fields] and [codec] of a record, and [codec], names and labels of an enum. It is registered with this module. *)

open Ppxlib

val model_core : loc:location -> type_declaration -> label_declaration list -> structure
val deriver_model : Deriving.t
