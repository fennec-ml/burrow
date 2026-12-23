(** MongoDB's messages: a header, then documents. *)

exception Malformed of string

type message = {
  id : int;
  command : Bson.t;  (** whole, with the documents that came beside it, and with ["$db"] *)
  size : int;  (** the bytes that it had *)
  old : bool;  (** an OP_QUERY, as some drivers begin with; it is answered in kind *)
  no_reply : bool;  (** the sender does not wait for an answer *)
  goes_on : bool;  (** the sender takes several answers, without asking for the next one *)
}

val parse : string -> message
(** @raise Malformed whatever the bytes are, and reads none beyond them *)

val header : int
(** So many bytes every message has. *)

val length : bytes -> int -> int
(** What the first four bytes of the message that begins there say, themselves included. *)

val reply : message -> ?nth:int -> ?more:bool -> (string * Codec.part) list -> bytes * int
(** The answer to it, and how many of the bytes that is.
    @param nth its number if there are several, from 0 on
    @param more whether another one follows *)

val request : id:int -> Bson.t -> string
