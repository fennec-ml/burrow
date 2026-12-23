(** The fields of a document by their names, however many there are and however many are asked for.

    {[
      let fields = Wide.of_fields [ ("a", Bson.int 1); ("b", Bson.int 2) ] in
      Wide.find fields "b" = At (1, Bson.int 2) && Wide.find fields "c" = Nowhere
    ]} *)

val narrow : int
(** So many are found sooner one by one than in a table. *)

val few : 'a list -> bool
(** Whether going through all of them for each of them is the fastest. *)

type 'a t

val of_fields : (string * 'a) list -> 'a t
(** This costs nothing yet. If more than a few are asked for, a table is made. *)

type 'a found = Nowhere | At of int * 'a

val find : 'a t -> string -> 'a found
(** The first field with this name, by its number. *)
