(** Who gives the values of fields, of many documents at once: see batch.h, where C has it. An index that has them in columns is one, and whoever calculates
    with them does not know where they come from. *)

type t
(** Good until whoever made it closes it. *)
