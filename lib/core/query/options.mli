(** The options of a stage or an operator. Each has its type, and each thing that can be wrong its number: the ones that are
    the default here are those of MongoDB's newer stages, the older ones have numbers of their own.

    {[
      let o = Options.read "$fill" [ "partitionBy"; "sortBy"; "output" ] spec in
      let output = Options.(need document o "output") and sort = Options.document o "sortBy" in
      fill output sort
    ]}
    @raise Refused.Refused in all of them *)

type t

val read : ?wrong:int -> ?unknown:int -> string -> string list -> Bson.t -> t
(** [read stage known spec]: [wrong] when it is no object, [unknown] when it has other options. *)

(** An option by its name. {!any} takes every type, and the others take null for no value, unless the stage is one of the older ones. *)
type 'a reader = t -> string -> 'a option

val any : Bson.t reader
val string : ?wrong:int -> string reader
val bool : ?wrong:int -> bool reader
val number : ?wrong:int -> Bson.t reader
val document : ?wrong:int -> Bson.t reader
val list : ?wrong:int -> Bson.t list reader

val path : ?wrong:int -> string list reader
(** The names in the path of a field. *)

val need : ?missing:int -> 'a reader -> t -> string -> 'a

val paths : t -> string -> string list
(** A list of paths, or none. *)

val at_paths : string list -> Bson.t
(** The expression for what a document has at these paths, by which others are told to be of the same partition: [{a: {b: "$a.b"}}]
    for [["a.b"]]. *)

val selector : ?vars:Vars.t -> Bson.t -> Matcher.t
(** All but [$near], which gives an order. *)

val constant : ?vars:Vars.t -> int -> Bson.t -> Bson.t
(** The value of an expression that must not depend on a document, or else is refused with this number. *)

val check_collection : string -> string -> unit
(** Of a stage, the name of a collection that it reads or writes. *)

val mentions : Vars.t -> Bson.t -> bool
(** Whether an expression, or all that holds some, speaks of one of these variables. *)

val is_steady : Bson.t -> bool
(** Whether a stage does the same each time, unlike a [$sample] and one with a [$rand]. *)

val looks_beside : Bson.t -> bool
(** Whether it asks for what lies beside a document. *)

val calls_functions : Bson.t -> bool
(** Whether it calls functions in JavaScript. Nobody knows of them whether they do. *)

val is_the_same : Bson.t -> bool
(** Whether it certainly does: it is steady and calls none. *)

type lets = {
  named : (string * Bson.t ref) list;  (** the variables alone that it gives *)
  bind : Bson.t -> unit;  (** gives them their values for a document *)
}

val lets : ?vars:Vars.t -> Bson.t -> lets
(** Of an option [let], with the variables around it. *)
