(** What an index knows of the documents themselves. Each has a number, given in the order in which they come; one that changes gets a new one. They lie 64 to
    a record, so that whoever goes through many of them reads few. *)

val add : Table.t -> first:int -> (string * Score.string_ array) option list -> unit
(** Those with the numbers from [first] on, by the ids of the documents, with their strings in order. A number can be left out. *)

val number : Table.t -> string -> int option
val count : Table.t -> int
val remove : Table.t -> string -> int -> unit

(** {2 Reading them} *)

val at_once : int

type t
(** A record, for the numbers from a multiple of {!at_once} on. *)

val near : Table.t -> int -> t
(** The one that this number is in. [near table] is good for several numbers, best for some that are close together. *)

val all : Table.t -> from:int -> t Seq.t
(** From the one with this number on. *)

val first : t -> int
(** The number of its first document. *)

val is_there : t -> int -> bool
(** Whether it was not removed. *)

val id : t -> int -> string option

val longest : t -> int -> Score.string_
(** Of one that is there, as {!Score.longest} says. *)

val strings : t -> int -> Score.string_ array
(** The same, all of them. *)
