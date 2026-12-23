(** What the operators of an update do to the value at their path. Where that is, {!Modifier} knows. *)

type context = {
  doc : Bson.t;  (** as it was before the update *)
  insert : bool;  (** an upsert is making it *)
  matched : int option;  (** what [$] stands for *)
  mutable wide : ((string * Bson.t) list * Bson.t Wide.t) list;  (** what is known by now of documents in it that have many fields *)
}

val context : ?matched:int -> insert:bool -> Bson.t -> context

type place = Top | Under of place * string | Nth of place * int
(** Where in the document: [a.3] is [Nth (Under (Top, "a"), 3)]. It becomes a text only when something is refused. *)

val name : place -> string
(** Of the last part. *)

val path : place -> string

type kind =
  | Puts  (** a value *)
  | Takes  (** elements out of an array *)
  | Pushes of (int -> bool)  (** elements into an array: whether one of so many is said to have got them at its end, or to be a new one *)

type t = {
  change : context -> place -> Bson.t -> Bson.t option;
      (** From the value, or {!Fold.missing}, to the new one, which can be missing too. [None] when there is nothing to do. The very
          same, by [==], is no change either, but one that is told of when something else changes. *)
  kind : kind;
}

val compile : ?now:int64 -> ?collation:Collation.t -> string -> path:string -> Bson.t -> t
(** From the name of the operator, which is refused if there is none, and its operand for one path. Without [$rename], which
    has two.
    @param path is for saying where the operand is wrong
    @param now what [$currentDate] is to take for the present
    @raise Refused.Refused *)

val rename : from:string -> into:string -> t
(** What happens at the new name. The old one is for [$unset]. *)

val index : string -> int
(** The element of an array that a name in a path means, or -1. More digits than MongoDB takes for a number are a name. *)

val uses : string -> Bson.t -> bool
(** Whether a selector has this operator, which is one about a whole document. *)

val selector : ?collation:Collation.t -> Bson.t -> Matcher.t
(** For the elements of an array, which cannot ask about the document around them.
    @raise Refused.Refused *)
