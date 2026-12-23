(** What the letters of a text count for in a text index: which separate words, which is the small one of a capital, and which is left of a letter without
    its diacritics.
    {[
      Letters.fold ~case:false ~diacritics:false "Über Élan" = "uber elan"
      && Letters.fold ~turkish:true ~case:false "DIŞ" = "dış"
    ]} *)

val separates : int -> bool
(** The letter with this code point stands between words. *)

val fold : ?turkish:bool -> ?case:bool -> ?diacritics:bool -> string -> string
(** The text with small letters unless [case] is true, and without diacritics unless [diacritics] is true; both are by default. In Turkish the small letter
    of I is ı, and that of İ is i. *)

val has : turkish:bool -> case:bool -> diacritics:bool -> string -> string -> bool
(** Whether a phrase, folded like that, is somewhere in the text up to its first zero byte, if this is folded too. It makes no other text of it. An empty phrase
    is in each text of which anything is left. *)
