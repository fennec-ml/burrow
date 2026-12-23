(** Collation elements, one after the other: what a text is to those who sort it. An element says something on each level. A primary
    weight, of four bytes, is that of a letter; a secondary one, of two, tells letters with different accents apart, and so does a
    tertiary one with small and capital letters and other ways to write the same. An element without a primary weight is an accent.
    Weights that end in zeros are written without them.
    {[
      let t = Elements.create 1 in
      Elements.add t 0x29000000 Elements.common;
      Elements.primary t 0 = 0x29000000 (* an a *)
    ]} *)

type t

val create : int -> t
(** With room for so many. *)

val copy : t -> t
val length : t -> int

val common : int
(** The secondary and the tertiary weight, in one number, that nearly every letter has. *)

val add : t -> int -> int -> unit
(** A primary weight, and the others in one number as in {!common}. *)

val set : t -> int -> int -> int -> unit
(** [set t i primary weights] *)

val append : t -> t -> at:int -> count:int -> unit
(** [append t other ~at ~count], some that another one has. *)

val primary : t -> int -> int
val weights : t -> int -> int

val to_list : t -> (int * int) list
(** The primary weight of each, and the others. *)

val secondary : t -> int -> int

val tertiary : t -> int -> int
(** Bits 15 and 14 say how a letter is written: 0 small or as there is no other way, 1 as [Dz], 2 capital. Bits 7 and 6 are the
    weight of the fourth level. *)
