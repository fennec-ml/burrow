(** Sets of characters, and which letters are the same but for their case.

    {[ Letters.(any_case (normal [ (107, 107) ])) = [ (75, 75); (107, 107); (0x212a, 0x212a) ] ]}

    for [k] is also [K], and the sign for Kelvin. *)

type set = (int * int) list
(** From which code point to which, in order and apart. *)

val normal : (int * int) list -> set
(** From ranges in any order that may overlap. *)

val last : int
(** The last code point there is. *)

val has : set -> int -> bool
val complement : set -> set

val any_case : set -> set
(** With all forms of its letters. *)

val small : int -> int
(** The small letter that all forms of a letter share. *)

val digit : set
val word : set
val space : set
val horizontal : set
val vertical : set

val ascii : string -> set option
(** The classes of POSIX: ["alpha"], ["punct"] and so on, of ASCII only. *)

val unicode : string -> set option
(** The same, of all characters. *)

val properties : (string -> (int * int) list option) ref
(** See {!Pattern.properties}. *)

val property : string -> set option
(** What [\p{Lu}] stands for: a property of Unicode, or one that PCRE2 has besides: [L&], [Any], [Xan], [Xwd], [Xsp] and [Xps]. *)
