(** The documents that a word is in, by their numbers in order, and how often it is in which of their strings.

    Nearly always it is there once, in the longest string: a mail is mostly its body. That takes a bit beside the distance to the number before, so a posting
    is one byte or two. *)

type places = (int * int) list
(** The strings, by their place among those of the document and in this order, and how often the word is in each. None is short for once in the longest string,
    or in the first of the longest. *)

val join : places -> places -> places
(** Of two words that count as one. *)

(** Some documents with a word, the last one first. *)
type t = Nothing | Document of { number : int; places : places; before : t }

(** {2 Writing} *)

type writer

val writer : unit -> writer
val restart : writer -> base:int -> unit
(** Empties it. The first number is written as its distance from [base]. *)

val add : writer -> int -> places -> unit
(** The next document. *)

val add_all : writer -> t -> unit

val documents : writer -> int
val bytes : writer -> Buffer.t

(** {2 Reading} *)

type reader

val reader : base:int -> length:int -> at:int -> string -> (unit -> string) -> reader
(** Of so many bytes, from a place in this text on and then in the texts that the function gives. It is at the first posting. *)

val next : reader -> unit

val document : reader -> int
(** [max_int] at the end. *)

val places : reader -> places
