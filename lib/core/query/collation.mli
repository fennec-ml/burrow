(** Text in the order of a language, as MongoDB's [collation] asks for it.
    {[
      let same_but_for_case = Collation.of_bson (Bson.doc [ ("locale", Bson.str "en"); ("strength", Bson.int 2) ])
    ]}
    There is one idea to it: a text has a sort key, bytes that are in the order of the language as the texts are, and the same for
    those that the collation takes for equal. {!val-value} puts it in the place of every text in a value. The values that a query names go
    through it once, those of an index when it is written, and what compares them does not know of it.

    The orders themselves are in the library [burrow.collation], which is too large for a browser to download without being asked. *)

type case_first = Off | Lower | Upper
type alternate = Non_ignorable | Shifted
type max_variable = Punct | Space

type settings = {
  locale : string;
  case_level : bool;
  case_first : case_first;
  strength : int;  (** 1 for letters alone, 2 for accents too, 3 for small and capital, 4 and 5 for what hardly anybody sees *)
  numeric_ordering : bool;
  alternate : alternate;  (** [Shifted] if spaces and punctuation do not count before the fourth level *)
  max_variable : max_variable;
  normalization : bool;
  backwards : bool;
}

type t = {
  settings : settings;
  key : string -> string;  (** the sort key of a text *)
  plain : string;  (** what C needs to make those of plain English text by itself, see lib/raw/collate.c; empty if it cannot *)
}

val of_bson : Bson.t -> t option
(** From [{locale: "en", strength: 2}] and its like. [None] is the order of the bytes, which is [{locale: "simple"}]. What MongoDB
    refuses is refused with its number. *)

val to_bson : t -> Bson.t
(** With all that was not said, as MongoDB shows it. *)

(** {2 In the place of a text}

    An operation without a collation has [None], and then nothing is replaced. *)

val value : t option -> Bson.t -> Bson.t
(** What a comparison sees of a value: sort keys instead of texts, however deep they are in it. Names of fields stay as they are. *)

val values : t option -> Bson.t list -> Bson.t list
(** {!val-value} of each. *)

val entry : t option -> Bson.t -> Bson.t
(** What a sort and an index see of it. As with MongoDB a [Symbol], which hardly anybody has any more, is no text to them. *)

val compare : t option -> Bson.t -> Bson.t -> int
(** {!Bson.compare} of what is seen of both. Who compares a value more than once takes {!value} of it before. *)

val has_text : Bson.t -> bool
(** Whether there is any in a value, for else it is the same with every collation. *)

val same : t option -> t option -> bool

(** {2 The languages} *)

type language = {
  usual : settings;  (** what is not said is as it is here *)
  make : settings -> t;
}

val languages : (string -> (language, string option) result) ref
(** The language with a name, or the name that may have been meant. [Burrow_system.install] sets it. *)

val version : string
(** The version that MongoDB gives its orders. *)
