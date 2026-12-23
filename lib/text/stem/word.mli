(** What the stemmers share: the letters of a word, the regions that Snowball counts from its vowels, and its endings.

    A word is a string in UTF-8. A place in it is the number of bytes before it, so it stays the same when the end of the word changes.
    {[
      let vowels = Word.set "aeiou" in
      Word.regions vowels "beautiful" = (5, 7)                 (* beaut|if|ul *)
      && Word.ending (Word.table [ "ful fully", `Cut ]) "beautiful" = Some (6, `Cut)
    ]} *)

(** {1 Letters} *)

type set

val set : string -> set
(** The letters of the string, up to U+04FF. *)

val before : set -> string -> int -> bool
(** The letter before this place is one of them. *)

val other_before : set -> string -> int -> bool
(** There is a letter before this place, and it is none of them. *)

val here : set -> string -> int -> bool
(** The letter at this place is one of them. *)

val next : string -> int -> int
(** The place behind the letter at this place. *)

val previous : string -> int -> int
(** The place before the letter that ends at this place. *)

val letters : string -> int
(** How many letters the word has. *)

val consonants : ?first:string -> ?between:string -> ?after:string -> ?also:(string -> int -> int option) -> set -> string -> string
(** Vowels that stand for a consonant, written as capitals: those of [first] at the beginning of the word, of [between] between two vowels, of
    [after] behind one, and the one that [also] names for a word and a place in it. As with {!replace}, the function for all words is made once. *)

(** {1 Regions} *)

val past : set -> string -> int -> int option
(** The place behind the first letter of the set, from this place on. *)

val past_other : set -> string -> int -> int option
(** The place behind the first letter that is not in the set, from this place on. *)

val region : set -> string -> int -> int
(** What lies behind the first letter outside the set that follows one of the set, from this place on; the end of the word if there is none. *)

val regions : set -> string -> int * int
(** R1 and R2: the {!region} of the word, and the region of that region. *)

val late_region : set -> string -> int
(** R1 of the Scandinavian languages: {!region}, but not before the fourth letter; the end of a word of less than three letters. *)

val romance_region : set -> string -> int
(** RV of the Romance languages: behind the second vowel if the second letter is a consonant; behind the next consonant if the first two are vowels;
    else behind the third letter. *)

(** {1 Endings} *)

type +'a table

val table : (string * 'a) list -> 'a table
(** Endings and what to do about them. Those of a kind stand in one string, separated by blanks. *)

val ending : ?from:int -> 'a table -> string -> (int * 'a) option
(** The longest ending of the word in the table that lies behind [from], 0 by default: the place where it begins, and its entry. *)

val ends : string -> string -> int -> bool
(** [ends word what at]: the word before the place [at] ends with [what]. *)

val upto : string -> int -> string
(** The word before a place. *)

val from : string -> int -> string
(** The word behind a place. *)

val without_last : string -> string
(** The word without its last letter. *)

val vowels_again : string -> string -> string
(** [vowels_again "UY" word]: these capitals become small, for they are what {!consonants} has made. *)

val replace : (string * string) list -> string -> string
(** Replaces every occurrence, from left to right.
    {[
      let without_umlauts = Word.replace [ ("ä", "a"); ("ö", "o"); ("ü", "u") ]   (* once *)
    ]} *)
