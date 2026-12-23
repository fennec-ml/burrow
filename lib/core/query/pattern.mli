(** Regular expressions as MongoDB has them: Perl's, over UTF-8, so [K.ln] finds "Köln" and [i] pairs [Ö] with [ö].

    Matching takes time linear in the text. Patterns with [\b], look-around or back-references cannot promise that: they
    backtrack, and are refused once that takes too long. *)

type t

val compile : ?options:string -> string -> t
(** [options] are the letters [i], [m], [s], [x] and [u].
    @raise Refused.Refused for a pattern that does not parse. *)

val source : t -> string * string
(** The pattern and its options. *)

val matches : t -> string -> bool

val exec : t -> from:int -> string -> (int * int) array option
(** The first match at or after the byte [from]: where it starts and ends, then each group, with [(-1, -1)] for one that took
    no part. *)

val prefix : t -> (string * bool) option
(** What every matching text begins with, for a pattern like [^abc], and whether all that begin so match. *)
