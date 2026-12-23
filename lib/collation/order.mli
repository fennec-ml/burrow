(** The order of the characters in a language: which {!Elements} each of them has, and some texts that are sorted as one letter.
    {[
      let t = Order.derive (Once.get Root.order) ~moves:[] in
      Order.define t [ Char.code 'c'; Char.code 'h' ] [ (0x38020000, Elements.common) ] (* ch comes after h, as the Czech have it *)
    ]} *)

type t

val create : classes:(int * int) list -> zeros:int list -> t
(** An empty one. The characters that are marks each with its combining class, and those that are the 0 of ten digits. *)

val with_moves : t -> (int * int) list -> t
(** The same order but for what a language does with whole scripts: from which primary weight on something is added to the first byte. *)

val derive : t -> moves:(int * int) list -> t
(** A copy {!with_moves}, to {!define} what a language has of its own. *)

val define : t -> int list -> (int * int) list -> unit
(** The elements of a character or of several, each a primary weight and the others. *)

val compose : t -> int -> int list -> unit
(** This character is the same as those. *)

(** {2 Asking} *)

type entry = private int
(** What there is to know of a character. *)

val find : t -> int -> entry
val unknown : entry

val implicit : int -> int
(** The primary weight of a character that is {!unknown}: an ideograph, or one that Unicode did not assign yet. *)

val composed : entry -> bool
(** Its elements are characters then, as primary weights. *)

val elements : t -> Elements.t
val at : entry -> int
val count : entry -> int

val those_of : t -> entry -> Elements.t
(** Its elements, if it is not {!composed}. *)

val elements_of : t -> int -> (int * int) list
(** Those of a character that is not composed, too. *)

val begins_longer : entry -> bool
(** Whether a longer text begins with it that has elements of its own. *)

val step : t -> int -> int -> int
(** Goes on in the tree of those from a node with a character. The node of the first character is the character itself; -1 if there is
    none that goes on so. *)

val ending : t -> int -> entry
(** What the text has that ends in this node. *)

val class_of : t -> int -> int
(** The combining class, 0 for what is no mark. *)

val digit : t -> int -> int
(** 0 to 9, or -1. *)

val moved : t -> int -> int
(** A primary weight as this language has it. *)

val moves : t -> (int * int) list

val compressible : int -> bool
(** Whether many letters share the first byte of this weight, which is then written once for several. *)

(** {2 Looking through one} *)

val characters : t -> int list
(** Those that are not {!unknown}. *)

val steps : t -> (int * int * int) list
(** All that {!step} knows: from which node, with which character, to which. What leads to a node is before what leads on. *)

val longer : t -> int list list
(** The texts of several characters that have elements of their own. *)
