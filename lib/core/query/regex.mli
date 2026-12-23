(** How a regular expression is written: the syntax of PCRE2, which MongoDB uses, read into a tree.

    Not read, and refused as such: a call of a group as in [(?1)], a condition as in [(?(1)a|b)], a verb as in [( *COMMIT)] except
    [( *UCP)] and [( *UTF)] at the beginning, a reference in what looks behind, [(?|], [\X] and [\C]. *)

type node =
  | Chars of Letters.set  (** one of these *)
  | Text of string  (** just this *)
  | Seq of node list
  | Alt of node list
  | Repeat of { node : node; min : int; max : int; greedy : bool }
  | Group of int * node
  | Atomic of node  (** what is not tried in another way once it has matched *)
  | Ahead of { wanted : bool; node : node }
  | Behind of { wanted : bool; nodes : (int * node) list }  (** one of them, and how many characters it takes *)
  | Back of { group : group; any_case : bool }  (** what the group has matched, once more *)
  | At of place
  | Edge of { wanted : bool; word : Letters.set }  (** between a word and what is none, or not there *)
  | Keep  (** the match begins only here *)

and place =
  | Start
  | Last  (** the end, or before a newline that ends the text *)
  | End
  | Line_start
  | Line_end
  | From  (** where the search began *)

and group = Nth of int | Named of string

type t = {
  node : node;
  groups : int;  (** how many there are *)
  names : (string * int) list;  (** in the order of the pattern *)
  refers : bool;  (** whether it has a [Back] *)
}

val unlimited : int
(** The [max] of a [Repeat] without one. *)

val parse : options:string -> string -> t
(** [options] are some of the letters [i], [m], [s] and [x].

    {[ (Regex.parse ~options:"" "a+").node = Repeat { node = Chars [ (97, 97) ]; min = 1; max = Regex.unlimited; greedy = true } ]}

    @raise Refused.Refused for what is not well-formed. *)
