(** The words of a document, as an index has them.
    {[
      Analysis.with_cache (fun cache ->
          let { Analysis.words; _ } = Analysis.of_document cache fields (Bson.doc [ ("subject", Bson.str "Houses, and a house") ]) in
          (* both of the stem "hous", with the forms "houses" and "house" *))
    ]} *)

type word = private {
  key : string;  (** {!Term.key} of its stem and its form *)
  stem : string;
  mutable last_string : int;
  mutable times : int;
  mutable places : Postings.places;
}

type t = {
  strings : Score.string_ list;  (** those with words that count, in the order of the document *)
  words : (word * Postings.places) list;  (** each of them, and where it is *)
  odd : bool;  (** the document may have a phrase of one word that none of these shows, see {!Term.odd} *)
}

type cache
(** What became of the words met before: most of a text is made of a few of them. *)

val with_cache : (cache -> 'a) -> 'a
(** One that nobody else uses meanwhile. *)

val of_document : cache -> Fields.t -> Bson.t -> t
(** @raise Query.Refused.Refused for a language that there is not *)
