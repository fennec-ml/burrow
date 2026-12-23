(** A part of an index: the words of some documents whose numbers follow each other. It is written once, from the first word to the last, and never changed.
    New documents get a part of their own, and {!Shelf} makes one of several from time to time.

    Two kinds of pages belong to it. Those of its words have, in order, each word, how many documents it is in, and where their list lies; a word is written
    as what it has not in common with the one before. The lists lie one after the other in the other pages. *)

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
(** The words from this one on. *)

val starting : Table.t -> t -> string -> entry list
(** Those that begin with this. *)

val postings : Table.t -> t -> entry -> Postings.reader
(** [postings table t] is good for several words, best for some that follow each other. *)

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

val remove : Table.t -> t -> unit
