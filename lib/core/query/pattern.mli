(** Regular expressions as MongoDB has them: those of PCRE2, over UTF-8, so [K.ln] finds "Köln" and [i] pairs [Ö] with [ö].

    {[ Query.Pattern.(matches (compile ~options:"i" "^k.ln$") "Köln") = true ]}

    All of Perl's syntax is there: groups with and without names, lazy and possessive quantifiers, atomic groups, what looks ahead
    and behind, references, and settings like [(?i)] inside the pattern; and with [( *UCP)] at its beginning [\w], [\d], [\s] and [\b]
    know all letters instead of ASCII only. Refused with 51091 are [\X], a call of a group as in [(?1)], a condition as in
    [(?(1)a|b)], [(?|...)], and other verbs as in [( *COMMIT)].

    One way after the other is tried until one matches, as Perl does it, because the captures depend on that. A match that takes long
    begins to remember where a loop has failed, so the likes of [(a+)+$] come to an end; what still takes too long is refused with
    51156. *)

type t
(** @canonical Burrow_core.Query.Pattern.t *)

val compile : ?options:string -> string -> t
(** [options] are the letters [i], [m], [s], [x] and [u].
    @raise Refused.Refused for a pattern that is not well-formed. *)

val source : t -> string * string
(** The pattern and its options. *)

val matches : t -> string -> bool

val exec : t -> from:int -> string -> (int * int) array option
(** The first match at or after the byte [from]: where it starts and ends, then each group, with [(-1, -1)] for one that took
    no part. *)

val is_text : t -> bool
(** Whether it is nothing but a text to look for, at the beginning or anywhere, which lib/raw does in C. *)

val prefix : t -> (string * bool) option
(** What every matching text begins with, for a pattern like [^abc], and whether all that begin so match. *)

val properties : (string -> (int * int) list option) ref
(** The characters that have a property of Unicode, from which to which, by its name as it stands in [\p{...}]: ["Lu"], ["L"] for all
    letters, ["Greek"], ["Script=Greek"], ["Emoji"], and [None] for a name that there is not. [\p{...}] and [( *UCP)] ask for them. [Burrow_system.install] has the
    tables. In JavaScript there are none unless you set this. *)
