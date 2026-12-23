(** How numbers and bytes are written, for [$convert].

    {[
      Notation.whole_of_text 16 "-ff" = -255L && Notation.hex "Hi" = "4869" && Notation.bytes_of_long ~big_endian:true 2 258L = "\001\002"
    ]} *)

exception Unfit
(** There is nothing of that type the value could become: refused, unless there is an [onError]. *)

val unfit : unit -> 'a
val or_unfit : 'a option -> 'a

(** {2 Numbers as text} *)

val whole_of_text : int -> string -> int64
(** In a base up to 36. *)

val text_of_whole : int -> int64 -> string

val nearest : least:float -> Decimal.t -> float -> float
(** The double that was made of a decimal, if it is as good: not infinite, and smaller than [least] only for a zero. *)

val float_of_text : string -> float
(** Reads what {!Decimal.of_string} reads. *)

(** {2 Bytes as text} *)

val hex : string -> string
(** In capitals. *)

val of_hex : string -> string
val uuid : string -> string
val of_uuid : string -> string
val base64_url : string -> string

val of_base64 : string -> string
(** Only what is padded as it should be. *)

val of_base64_url : string -> string
(** Padded or not. *)

(** {2 Numbers as bytes} *)

val bytes_of_long : big_endian:bool -> int -> int64 -> string
(** The lowest so many bytes of it. *)

val long_of_bytes : big_endian:bool -> string -> int64
(** Up to eight, with their sign. *)

val stored : int -> string -> string
(** The bytes of binary data as BSON has them: the old subtype 2 says its length twice. *)
