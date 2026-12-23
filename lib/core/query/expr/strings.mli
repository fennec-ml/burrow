(** Strings, by bytes and by characters: [{$substrCP: ["Köln", 1, 2]}] is ["öl"], [{$split: ["a-b", "-"]}] is [["a", "b"]]. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$concat"]. *)
