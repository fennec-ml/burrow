(** What a collation document says, [{locale: "en", strength: 2}] and its like. *)

type case_first = Off | Lower | Upper
type alternate = Non_ignorable | Shifted
type max_variable = Punct | Space

type t = {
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

val of_bson : usual:(string -> (t, string option) result) -> Bson.t -> t option
(** [None] for [{locale: "simple"}]. What MongoDB refuses is refused with its number.
    @param usual what a language has where nothing is said, or the name that may have been meant if there is none with this one *)

val root : t
(** What is usual where a language does not say something else. *)

val completed : Bson.t -> Bson.t
(** A collation document with what {!root} has where it says nothing, but for [backwards]. *)

val to_bson : t -> Bson.t
(** With all of it, and the version that MongoDB gives its orders. *)
