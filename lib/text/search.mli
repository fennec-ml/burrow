(** A [$text], read.
    {[
      let search = Search.make ~language:Language.none "coffee \"Iced tea\" -milk" in
      search.terms = [ "coffee"; "iced"; "tea" ] && search.not_terms = [ "milk" ] && List.map (fun (p : Search.phrase) -> p.text) search.phrases = [ "Iced tea" ]
    ]} *)

type phrase = private {
  text : string;  (** as it was written *)
  folded : string;  (** as it is looked for in a text that is folded likewise *)
  turkish : string;  (** and in a Turkish one *)
}

type t = private {
  language : Language.t;
  case : bool;  (** whether it counts *)
  diacritics : bool;
  terms : string list;  (** any of them is enough, and each adds to the score; sorted and distinct, as an index has them *)
  phrases : phrase list;  (** all of them; their words are among the terms *)
  not_terms : string list;  (** none of them, with case and diacritics if they count *)
  not_phrases : phrase list;
  exact : string list option;  (** if case or diacritics count: the terms with them, of which a document needs one too *)
}

val make : ?case:bool -> ?diacritics:bool -> language:Language.t -> string -> t
(** Words are cut as the language cuts them. A minus behind a blank, or at the beginning, excludes everything up to the next blank. *)

val fold : t -> Language.t -> string -> string
(** A text of this language as phrases are looked for in it. *)

val in_language : Language.t -> phrase -> string
(** What is looked for there. *)
