(** What a condition that is written as an expression says of single fields, as [{$and: [{$gte: ["$at", …]}, {$eq: ["$shop", "$$shop"]}]}] does. An index
    can find the documents for that, and lib/raw can ask one that is not decoded. *)

type sign = Equal | Different | Less | At_most | More | At_least | Among

type 'a t =
  | Compares of string * sign * 'a  (** what is at this path, with something that is the same for all documents *)
  | All of 'a t list
  | Any of 'a t list
  | Other of Bson.t  (** what it is otherwise *)

val read : (Bson.t -> 'a option) -> Bson.t -> 'a t
(** The function says what an expression is if that is the same for all documents. *)

val expression : string -> sign -> Bson.t -> Bson.t
(** Such a comparison with a value, or with {!Fold.missing}, written as an expression. *)
