(** Whether an index has of its documents just the words that they have.

    Nobody looks for each word of each document: all lists of the index are read once, from the first to the last, and for each document what they say of it
    is added up to one number. It has to be the one that the document itself gives. *)

val inspect : Fields.t -> Table.t -> Query.Text_index.inspection
