(** The words that were met before, by how they stand in a text. Most of a text is made of a few of them, and what a word is known by is found out once. *)

type word = private {
  key : string;  (** {!Term.key} of its stem and its form *)
  head : int;  (** how [key] begins, for {!order} *)
  mutable string : int;  (** the last string that has it, by its {!new_string}, *)
  mutable times : int;  (** how often it is there, *)
  mutable before : (int * int) list;  (** and in the strings of the same document before that one: this is where {!Analysis} counts *)
  mutable list : Postings.writer;
}

val order : word -> word -> int
(** That of the keys. *)

type t

val make : unit -> t

val use : (t -> 'a) -> 'a
(** One that nobody else uses meanwhile. When it has been idle for some time the garbage collector takes it. *)

type table
(** The words of one language. *)

val table : t -> Language.t -> table

val find : table -> string -> int -> int -> word
(** The word between two places of a text. *)

val left_out : word
(** What every word is that its language leaves out. *)

val new_string : t -> int
(** A number that is larger than those of all strings before. *)

(** {2 Counting} *)

val count : word -> string:int -> first:int -> bool
(** Once more in this string. True if it was in none since [first]. *)

(** {2 The documents that have it} *)

val add : word -> int -> Postings.places -> bool
(** One more, as for {!Postings.add}. True if it is the first. *)

val take : word -> Postings.writer
(** All that were added, and the word forgets them. *)
