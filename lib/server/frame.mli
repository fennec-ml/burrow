(** MongoDB's messages: a header, then documents. *)

exception Malformed of string
(** What comes after it could be anything. *)

type message = {
  id : int;
  command : (Bson.t, int * string) result;
      (** whole, with the documents that came beside it, and with ["$db"]; or what is wrong with it, with MongoDB's number, for its sender *)
  documents : string list;  (** but for those that came beside an [insert], which are as they were sent, and not in [command] *)
  size : int;  (** the bytes that it had *)
  old : bool;  (** an OP_QUERY, as some drivers begin with; it is answered in kind, if it is a command *)
  no_reply : bool;  (** the sender does not wait for an answer *)
  goes_on : bool;  (** the sender takes several answers, without asking for the next one *)
}

val parse : string -> message
(** Whatever the bytes are, none beyond them is read.
    @raise Malformed for another operation, unknown flags, or a length or a checksum that is not true *)

val no_more : int
(** The number for a query of the old kind that is not a command. Who still asks so finds what is wrong with it in ["$err"]. *)

val header : int
(** So many bytes every message has. *)

val length : bytes -> int -> int
(** What the first four bytes of the message that begins there say, themselves included. *)

type piece = Bytes of bytes * int * int  (** from there, and until there *) | Memory of Codec.memory * int  (** so many bytes *)

val reply : message -> ?nth:int -> ?more:bool -> (string * Codec.part) list -> piece list * int
(** The answer to it, one piece behind the other, and how long it is. A short one is a single piece of bytes of its own.
    @param nth its number if there are several, from 0 on
    @param more whether another one follows *)

val whole : (string * Codec.part) list -> string
(** The document that it answers with, in one piece. *)

val size : (string * Codec.part) list -> int
(** How long the message is that answers so. *)

val request : id:int -> Bson.t -> string
