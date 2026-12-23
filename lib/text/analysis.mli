(** The words of a document, as an index has them.
    {[
      Vocabulary.use (fun vocabulary ->
          Analysis.document vocabulary fields (Bson.doc [ ("subject", Bson.str "Houses, and a house") ]) (fun word places ->
              (* called for two words, both of the stem "hous", with the forms "houses" and "house" *) ()))
    ]} *)

type t = {
  strings : Score.string_ array;  (** those with words that count, in the order of the document *)
  odd : bool;  (** a phrase may be in the document that none of the words shows, see {!Term.odd} *)
  languages : Language.t list;  (** the ones its strings are in *)
}

val document : Vocabulary.t -> Fields.t -> Bson.t -> (Vocabulary.word -> Postings.places -> unit) -> t
(** Calls the function for each word and where it is, at the end.
    @raise Query.Refused.Refused for a language that there is not, before any of the calls *)
