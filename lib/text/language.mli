(** The languages of a text index: which of their words it leaves out, and what it cuts off the others so that "running" finds "runs".
    {[
      let german = Option.get (Language.of_name "de") in
      Language.stem german "Häuser" = "haus" && Language.leaves_out german "Über"
    ]} *)

type t = private {
  name : string;  (** as MongoDB calls it, ["german"] *)
  turkish : bool;  (** the small letter of I is ı *)
  apostrophe : bool;  (** an apostrophe belongs to the word: don't *)
  stop_words : string array;
  stem : string -> string;
}

val of_name : string -> t option
(** A name or a code of two letters, in capitals or not: danish da, dutch nl, english en, finnish fi, french fr, german de, hungarian hu, italian it, norwegian nb,
    portuguese pt, romanian ro, russian ru, spanish es, swedish sv, turkish tr, and none, which has no stop words and cuts nothing. *)

val none : t

val stem : ?case:bool -> ?diacritics:bool -> t -> string -> string
(** What a word is known by. [case] and [diacritics] say what counts, as in {!Letters.fold}. *)

val leaves_out : t -> string -> bool
(** Whether it is one of the words that are in every text, or has nothing but U+FEFF. Case never counts here, and diacritics do. *)

val known_by : t -> string -> (string * string) option
(** Its {!stem}, and the word itself in small letters without diacritics, unless it is one that is {!leaves_out}: both at once. *)

val whole : string -> string
(** A word without its U+FEFF: nothing is left of these, whatever counts. *)
