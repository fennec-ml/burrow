(** Regular expressions: [{$regexFind: {input: "Köln", regex: "l."}}] is [{match: "ln", idx: 2, captures: []}]. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$regexMatch"]. *)

val compile : string -> Bson.t -> Bson.t -> Pattern.t option
(** For the operator named first, from a pattern and its options; [None] for a pattern that is null or missing. *)

val check_input : string -> string -> unit
(** For the operator named first: no pattern looks through what is no UTF-8. *)

val all_matches : at_end:bool -> Pattern.t -> string -> (int * int) array list
(** One after the other, each as {!Pattern.exec} tells it. [at_end] is whether nothing may also be found behind the last character. *)
