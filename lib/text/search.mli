(** A [$text], read.
    {[
      let search = Search.make ~language:Language.none "coffee \"Iced tea\" -milk" in
      Term.Set.elements search.terms = [ "coffee"; "iced"; "tea" ] && List.map (fun (p : Search.phrase) -> p.text) search.phrases = [ "Iced tea" ]
    ]} *)

type phrase = private {
  text : string;  (** as it was written *)
  folded : string;  (** as it is found in a text that is folded, see {!Letters.fold} *)
  turkish : string;  (** and in a Turkish one *)
  terms : Term.Set.t;  (** those of its words that count *)
}

type t = private {
  language : Language.t;
  case : bool;  (** whether it counts *)
  diacritics : bool;
  terms : Term.Set.t;  (** any of them is enough, and each adds to the score *)
  phrases : phrase list;  (** all of them; their words are among the terms *)
  not_terms : Term.Set.t;  (** none of them, with case and diacritics if they count *)
  not_phrases : phrase list;
  exact : Term.Set.t option;  (** if case or diacritics count: the terms with them, of which a document needs one too *)
}

val make : ?case:bool -> ?diacritics:bool -> language:Language.t -> string -> t
(** Words are cut as the language cuts them. A minus behind a blank, or at the beginning, excludes everything up to the next blank. *)

val is_in : t -> Language.t -> string -> phrase -> bool
(** Whether a text of this language has the phrase. *)
