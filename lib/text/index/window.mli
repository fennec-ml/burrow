(** 64 documents at a time, those of a record of {!Documents}: which of them have the words that somebody looks for, and how well they answer.

    What a word says of the documents that it is in are bits of a number, and a document has those of all its words. *)

val met : int
(** It has one of the words that are looked for. *)

val excluded : int
(** It has one that it must not have. *)

val bits : int
(** How many others a word can say. *)

val bit : int -> int
(** The one with this number, from zero on. One for which there is no room is zero, and says nothing. *)

type word = {
  postings : Postings.reader;
  at : int;  (** the place among the words that are looked for; all forms of one have the same *)
  says : int;
  documents : int;  (** how many have it, also of those that are not there any more *)
}

type candidate = {
  number : int;
  score : float;  (** zero if nobody asked for it *)
  said : int;
  is_likely : bool;  (** all is said of it that is said of those that most likely are what is looked for *)
}

type t
(** The room that this takes, for one window after the other. *)

val make : unit -> t

val read :
  t -> Documents.t Lazy.t -> first:int -> weights:float array option -> removed:bool -> passed:int array -> likely:int -> word list list -> candidate list
(** The documents from [first] on that have one of these words and none that is {!excluded}: each list is the forms of one word, which are read up to the end of
    the window.
    @param weights those of the index, if the scores are asked for
    @param removed whether some of the documents may not be there any more
    @param passed counts at the place of each word how many entries were read *)
