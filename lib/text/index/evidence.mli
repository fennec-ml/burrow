(** What the words of an index say about a phrase, so that few documents have to be read for one.

    A phrase of one word is in every document with a form that has it inside: "cat" is in "concatenate". Of a phrase of several words a document needs a form
    that ends like its first word, one that begins like its last, and those in between.

    Phrases are folded here as the texts are, see {!Letters.fold}. *)

type need
(** What a form has to do. *)

type needs = private { is_one_word : bool; each : need list }

val needs : string -> needs
(** Those of a phrase, or of its first words if it is very long. *)

val meets : Term.form -> need -> bool

val shows : Term.form -> needs -> bool
(** Whether every document with this form has the phrase. *)

(** {2 All words of a part} *)

type t

val start : Table.t -> Segment.t -> prefix:string -> languages:Language.t list -> needs option list -> t
(** For each phrase, if the words can say anything of it. Nothing is read yet. [languages] are those of the documents. *)

val go_on : Table.t -> Segment.t -> prefix:string -> t -> unit
(** Reads some of the words of the part that begin with [prefix]: that takes about as long as to look for the phrases in one document. So whoever does it for each
    document that was read in vain never spends more than twice the time that was needed, whatever would have been better. *)

type answer = Yes | No | Unsure  (** only the document itself can tell *)

val ask : t -> int -> answer list
(** Whether the document with this number has each of the phrases. It is never [No] before all words were read. *)
