(** How a word is written in an index: its stem and then the form in which it stands in the text, so that all forms of a stem lie together.

    The stem answers what a document is about, and the form, in small letters without diacritics, whether a phrase of one word can be in it, without a look
    at the document.
    {[
      let key = Term.key ~stem:"hous" ~form:"houses" in
      String.starts_with ~prefix:(Term.of_stem "hous") key && Term.form key = "houses"
    ]} *)

val key : stem:string -> form:string -> string

val of_stem : string -> string
(** What the keys of all its forms begin with, and no others. *)

val stem : string -> string
(** Of a key, as {!longest} says. *)

val form : string -> string

val longest : int
(** The bytes that are kept of a stem and of a form. A longer stem is known by its beginning and a hash; of a longer form the end is lost. *)

val odd : string
(** Stands for the documents with a phrase of one word that none of their forms shows: ["ab^cd"] has the two words ["ab"] and ["cd"], and the phrase
    ["abcd"], for nothing is left of [^] in one. *)
