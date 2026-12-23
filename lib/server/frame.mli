(** MongoDB's messages: a header, then documents. *)

exception Malformed of string

type message = {
  id : int;
  command : Bson.t;  (** whole, with the documents that came beside it, and with ["$db"] *)
  size : int;  (** the bytes that it had *)
  old : bool;  (** an OP_QUERY, as some drivers begin with; it is answered in kind *)
  no_reply : bool;  (** the sender does not wait for an answer *)
}

val parse : string -> message
(** @raise Malformed whatever the bytes are, and reads none beyond them *)

val header : int
(** So many bytes every message has. *)

val length : bytes -> int -> int
(** What the first four bytes of the message that begins there say, themselves included. *)

val reply : message -> (string * Codec.part) list -> bytes * int
(** The answer to it, and how many of the bytes that is. *)

val request : id:int -> Bson.t -> string
