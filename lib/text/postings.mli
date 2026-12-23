(** The documents that a word is in, by their numbers in order, and how often it is in which of their strings.

    Nearly always it is nowhere but in the longest string, for a mail is mostly its body, and there it is once. A bit says so beside the distance to the number
    before, so that a posting is one byte or two. *)

type places = {
  longest : int;  (** how often it is in the longest string, or in the first of the longest *)
  others : (int * int) list;  (** which of the others it is in, by their place among all strings of the document and in this order, and how often *)
}

val once : places
(** In the longest string, and nowhere else. *)

val join : places -> places -> places
(** Of two words that count as one. *)

val join_others : (int * int) list -> (int * int) list -> (int * int) list

(** {2 Writing} *)

type writer

val writer : unit -> writer
val restart : writer -> base:int -> unit
(** Empties it. The first number is written as its distance from [base]. *)

val add : writer -> int -> places -> unit
(** The next document. *)

val documents : writer -> int
val length : writer -> int

val bytes : writer -> Bytes.t
(** So many of them count, from the first on. *)

(** {2 Reading} *)

type reader

val reader : base:int -> upto:int -> length:int -> at:int -> string -> (unit -> string) -> reader
(** Of so many bytes, from a place in this text on and then in the texts that the function gives. It is at the first posting. No document can have the number
    [upto] or a larger one: that and numbers that are too long are {!Varint.malformed}, here and in all that follows. *)

val next : reader -> unit

val skip : reader -> int -> int
(** Up to this document or the next one behind it. It says how many were skipped. *)

val document : reader -> int
(** [max_int] at the end. *)

val places : reader -> places

val longest : reader -> int
val others : reader -> (int * int) list
(** The same one by one, which takes no memory. *)
