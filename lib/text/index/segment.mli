(** A part of an index: the words of some documents whose numbers follow each other. It is written once, from the first word to the last, and never changed.
    New documents get a part of their own, and {!Shelf} makes one of several from time to time.

    Two kinds of pages belong to it. Those of its words have, in order, each word, how many documents it is in, and where their list lies; a word is written
    as what it has not in common with the one before, and in front stand the {!Pairs} of all of them. The lists lie one after the other in the other pages. *)

type t = {
  id : int;
  first : int;  (** the number of its first document *)
  next : int;  (** and the one after its last *)
  documents : int;
  removed : int;  (** so many of these at most are not there any more *)
}

type entry = { word : string; documents : int; at : int;  (** in the bytes of all lists *) length : int }

(** {2 Reading} *)

val entries : Table.t -> t -> from:string -> entry Seq.t
(** The words from this one on, to be gone through once. *)

val starting : Table.t -> t -> string -> entry list
(** Those that begin with this. *)

val postings : Table.t -> t -> entry -> Postings.reader
(** [postings table t] is good for several words, best for some that follow each other. *)

(** {3 Page by page}

    For who looks at all words: this makes no strings of them. *)

val pages : Table.t -> t -> from:string -> (string * string) Seq.t
(** The pages with the words from this one on, each with the last word in it. *)

(** A place in a page, at one of its words after the other. *)
type place = private {
  reader : Varint.reader;
  mutable word : Bytes.t;  (** where it is only until the next one *)
  mutable length : int;  (** so many of these bytes are the word *)
  mutable documents : int;
  mutable at : int;
  mutable bytes : int;
}

val before_first : string -> place
val next : place -> bool
(** Goes to the next word, if there is one. *)

val entry : place -> entry
(** What is there. *)

(** {2 Writing} *)

type writer

val writer : Table.t -> id:int -> at:int -> writer
(** [at] is where it had got to, as {!pause} said, or zero. *)

val add : writer -> string -> Postings.writer -> unit
(** The next word. *)

val written : writer -> int
(** How many bytes. *)

val pause : writer -> int
(** Everything is in the table. If it is the end nothing else has to be done. *)

val remove : Table.t -> int -> most:int -> int
(** So many pages of the part with this id, and how many there were. *)
