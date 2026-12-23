(** What the words of an index say about a phrase, so that few documents have to be read for one.

    A phrase of one word is in every document with a form that has it inside: "cat" is in "concatenate". Of a phrase of several words a document needs a form
    that ends like its first word, one that begins like its last, and those in between.

    Phrases are folded here as the texts are, see {!Search.in_language}. *)

val shows : form:string -> string -> bool
(** Whether every document with this form has the phrase. *)

type t

val read : Table.t -> Segment.t -> prefix:string -> languages:Language.t list -> string option list -> t list
(** For each phrase, if there is any. This goes once through all the words of a part that begin with [prefix]. [languages] are those of the documents. *)

type answer = Yes | No | Unsure  (** only the document itself can tell *)

val ask : t -> int -> answer
(** Whether the document with this number has the phrase. *)
