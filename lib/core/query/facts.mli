(** What a selector says for sure of every document that it lets through. *)

type t = {
  name : string;  (** the path of a field *)
  condition : Selector.condition;  (** which some value there meets *)
  elements : (int * int) list;
      (** The [$elemMatch]es that ask for it: how many names lead to the array, and which one it is, since all that one of them
          asks has to hold of the same element. *)
}

val conjuncts : Selector.node -> Selector.node list
(** What all has to hold. *)

val of_nodes : Selector.node list -> t list * bool
(** What is known if all of these hold, and whether that is all they say. *)

val implied : ?collation:Collation.t -> t list -> Selector.node -> bool
(** Whether this holds, too. Says no when in doubt, and so where one of both compares a text by another collation than this. *)
