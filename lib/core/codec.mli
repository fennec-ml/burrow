(** BSON's binary form, byte for byte as every MongoDB driver has it: what is on disk, on the wire and given to libmongoc.

    {[
      let bytes = Codec.encode Bson.(doc [ ("item", str "shoe"); ("stock", int 4) ]) in
      Codec.decode_fields [ "stock" ] bytes (* {"stock": 4} *)
    ]} *)

exception Malformed of string
(** For bytes that are no BSON. Nothing is read beyond them, whatever lengths they claim. *)

val deepest : int
(** 200 levels of documents and arrays, the outermost included: no document that can be read has more, but for a message. *)

val most_bytes : int
(** 64 MB: nothing that is written has more. *)

val too_deep : unit -> 'a
(** @raise Refused.Refused with 15 *)

val encode : ?deepest:int -> Bson.t -> string
(** Raises [Invalid_argument] for anything but a document, or an ObjectId that is none.
    @param deepest how many levels there may be, {!val:deepest} if it is not given
    @raise Refused.Refused if there are more of them (15), or more bytes than {!most_bytes} (10334), or if a zero byte is in a field name (9867600) or in
    a regular expression (51109) *)

val length : ?deepest:int -> ?strict:bool -> Bson.t -> int
(** How many bytes {!encode} makes, without making them, and however deep it is if [deepest] is not given. Of another value it is
    what it takes in a document, beside its name and the byte for its type.
    @param strict whether a zero byte is refused where {!encode} does *)

type memory = (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

type apart = {
  documents : int;
  size : int;  (** the bytes of all its elements *)
  pieces : (memory * int) list;  (** one behind the other, so many bytes of each *)
}
(** An array that is encoded already, in memory that is not OCaml's. *)

type part = Value of Bson.t | Raw of string  (** an encoded document *) | Raws of string list | Apart of apart | Parts of (string * part) list

val assemble : (string * part) list -> string
(** A document around others that are encoded already and stay as they are. None can be {!constructor:Apart}. *)

val assemble_after : int -> (string * part) list -> bytes * int * (int * apart) list
(** The same after so many bytes, which are left for a header, and where it ends. What is behind that has no meaning. The arrays that are {!constructor:Apart}
    are not copied: the lengths count them, and they belong to these places. *)

val decode : string -> Bson.t
(** @raise Refused.Refused if more than 200 levels are in the outermost one (15) *)

val decode_at : string -> int -> Bson.t * int
(** The document that starts there, and where it ends. If it is nested too deeply, what is refused names the way to that place. *)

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

val object_id_bytes : ?before:string -> string -> string
(** The 12 bytes of an ObjectId in hexadecimal, and something before them. Raises [Invalid_argument] if it is none. *)
