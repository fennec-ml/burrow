(** The fields of a document by their names, however many there are and however many are asked for.

    {[
      let find = Wide.finder ~asked:2 [ ("a", Bson.int 1); ("b", Bson.int 2) ] in
      find "b" = Some ("b", Bson.int 2) && find "c" = None
    ]} *)

val narrow : int
(** So many are found sooner one by one than in a table. *)

val few : 'a list -> bool
(** Whether going through all of them for each of them is the fastest. *)

val finder : asked:int -> (string * 'a) list -> string -> (string * 'a) option
(** The first field with a name, the very one that is in the list. For more than a few that somebody will ask for, a table is made.
    @param asked for how many names *)
