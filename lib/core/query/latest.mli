(** Fields of which one can come again: its latest value counts, in the place of the first. That is how [$mergeObjects] and
    [$arrayToObject] make a document.

    {[
      Latest.of_list [ ("a", Bson.Int 1); ("b", Bson.Int 2); ("a", Bson.Int 3) ] = [ ("a", Bson.Int 3); ("b", Bson.Int 2) ]
    ]} *)

type t

val make : unit -> t
val set : t -> string * Bson.t -> unit

val fields : t -> (string * Bson.t) list
(** All so far; more can be set after it. *)

val of_list : (string * Bson.t) list -> (string * Bson.t) list
