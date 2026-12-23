(** BSON's binary form, byte for byte as every MongoDB driver has it: what is on disk, on the wire and given to libmongoc. *)

exception Malformed of string
(** For bytes that are no BSON. Nothing is read beyond them, whatever lengths they claim. *)

val encode : ?deepest:int -> Bson.t -> string
(** @param deepest how many levels of documents and arrays there may be, and it is {!Refused.Refused} if there are more
    @raise Invalid_argument for anything but a document, a field name with a zero byte or an ObjectId that is none *)

val length : ?deepest:int -> Bson.t -> int
(** How many bytes {!encode} makes, without making them. Of another value it is what it takes in a document, beside its name and
    the byte for its type. *)

type part = Value of Bson.t | Raw of string  (** an encoded document *) | Raws of string list | Parts of (string * part) list

val assemble : (string * part) list -> string
(** A document around others that are encoded already and stay as they are. *)

val assemble_after : int -> (string * part) list -> bytes * int
(** The same after so many bytes, which are left for a header, and where it ends. What is behind that has no meaning. *)

val decode : string -> Bson.t

val decode_at : string -> int -> Bson.t * int
(** The document that starts there, and where it ends. *)

val decode_fields : string list -> string -> Bson.t
(** Only these top-level fields, in the order of the document. The others are stepped over, which is much faster. *)

val within : string -> string -> string option
(** The document that an encoded one has in this field, as it is. *)

val length_at : string -> int -> int
(** How long the document that starts there says it is. *)

val in_order : string -> string
(** The options of a pattern as BSON has them: by the alphabet. *)

val decimal_bytes : Decimal.t -> string
(** The 16 bytes of a Decimal128. *)

val object_id_bytes : string -> string
(** The 12 bytes of an ObjectId in hexadecimal. *)
