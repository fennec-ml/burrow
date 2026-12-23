(** What a language does to the order that all have in common, see {!Languages}. *)

type ideographs =
  | As_all
  | Sorted of { first : int; text : string }
      (** In the order of this text, before all others. [一-三] are all from the first to the last. Their weights begin with the byte [first]. *)
  | By_reading of string  (** Korean syllables, each followed by the ideographs that are read like it *)

type t = private {
  name : string;
  usual : Query.Collation.settings;
  like : string option;  (** what it says is said to that one, and not to the common order *)
  moves : (int * int) list;  (** other places for whole scripts, see {!Order.derive} *)
  letters : string;
  ideographs : ideographs;
}

val make :
  ?usual:Query.Collation.settings -> ?like:string -> ?moves:(int * int) list -> ?ideographs:ideographs -> string -> string -> t
(** The name, and the elements of its letters. A letter can be several characters, and have several elements:
    {[ make "cs" "č=2b04 Č=2b04//86 ch=3802" ]}
    An element is written as its weights, see {!Elements}, without the zeros at their ends, and without those that nearly all letters have. *)

val root : Query.Collation.settings
(** What is usual where a language does not say something else. *)

val order : base:Order.t -> t -> Order.t
