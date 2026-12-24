(** Bytes as base64 text, for extended JSON.

    {[
      Base64.encode "burrow" (* "YnVycm93" *)
    ]} *)

val encode : string -> string

val decode : string -> string option
(** [None] for text that is not base64. Padding is optional. *)
