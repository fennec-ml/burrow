(** Bytes as base64 text, for extended JSON. *)

val encode : string -> string

val decode : string -> string option
(** [None] for text that is not base64. Padding is optional. *)
