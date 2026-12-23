(** The order a sort specification asks for: [{age: -1, name: 1}].

    A field that holds an array sorts by its smallest element going up and its largest going down, as in MongoDB. *)

type t

val compile : Bson.t -> t
(** @raise Refused.Refused for a direction other than 1 and -1. *)

val fields : t -> (string * int) list
(** Each field with 1 or -1. *)

val compare : t -> Bson.t -> Bson.t -> int

val sort : ?limit:int -> t -> Bson.t list -> Bson.t list
(** Stable. With [limit], only the first so many, and at the price of only so many. *)

val keys : t -> Bson.t -> (Bson.t * bool) list
(** The value that a document goes by for each field, and whether that one goes down. *)

val sort_by : ?limit:int -> t -> ('a -> Bson.t) -> 'a Seq.t -> 'a list
(** The same for anything that has a document to sort by. With [limit] it keeps no more than so many at a time. *)
