(** Which letters follow each other in the forms of some words, and with which two each form ends. A page of words begins with that, and who looks for the
    forms with "atena" in them, "concatenate" for one, reads only the pages that have "at", "te", "en" and "na": one in many.
    {[
      let set = Pairs.empty () in
      Pairs.add set (Term.key ~stem:"concaten" ~form:"concatenate") ~from:0;
      let page = Pairs.to_string set in
      Pairs.may_be_in (Pairs.of_text "atena") page && Pairs.may_be_in (Pairs.of_text ~is_last:true "nate") page && not (Pairs.may_be_in (Pairs.of_text "dog") page)
    ]} *)

(** {2 In a page} *)

val size : int
(** The bytes that a set takes. *)

type set

val empty : unit -> set
val clear : set -> unit

val add : set -> string -> from:int -> unit
(** The form in a key, see {!Term.key}. The word before it had the same letters up to this place. *)

val to_string : set -> string

(** {2 In a text} *)

type t

val of_text : ?is_first:bool -> ?is_last:bool -> string -> t
(** Of what is to be in a form, at its beginning or at its end. *)

val may_be_in : t -> string -> bool
(** Whether a page that begins with a set can have such a form. *)

val may_begin_otherwise : t -> string -> bool
(** Whether it can have one that begins like this, but not with its stem: the others lie where their stem does. *)
