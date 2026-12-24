(** Dotted paths, walked as MongoDB walks them: [emails.address] looks into every element of an array of documents, and
    [emails.0.address] into the first as well.

    {[
      let is_hers = Bson.equal (Bson.str "ada@example.com") in
      Query.Path.exists (Query.Path.parse "emails.address") ~open_last:true ~missing:false is_hers user
    ]} *)

type t = private { name : string; index : int;  (** -1 unless [name] is a number *) rest : t option }
(** @canonical Burrow_core.Query.Path.t *)

val parse : ?digits:bool -> string -> t
(** [digits] makes a number of whatever consists of them: then [01] does not name a field where there is an array, but an element
    that none has. *)

val of_names : string list -> t
(** Fields with these very names, dots and all, each inside of the one before. *)

val under : string list -> t option -> t option
(** The same, and in the last one of them this path. *)

val to_string : t -> string

val compare : t -> t -> int
(** Some order, for whoever has many of them. *)

val unnumbered : t -> t
(** The same path, where a number is nothing but the name of a field, as in an expression. *)

val has_number : t -> bool
(** Whether one of the names can be the number of an element. *)

val is_longer : string -> than:int -> bool
(** Whether it has more names. *)

val most : int
(** So many names a path may have where MongoDB computes with it: 200. *)

val check_length : string -> unit
(** In an update and in an index it may have 255.
    @raise Refused.Refused for more *)

val names : ?most:int -> string -> string list
(** The parts of a path that a projection, a sort or a stage names.
    @param most how many there may be, {!val:most} if it is not given
    @raise Refused.Refused for more of them, and for names that MongoDB does not allow there: empty ones, and those that begin with [$] *)

val check_name : ?alone:bool -> ?of_:string -> string -> unit
(** The same for one name. [of_] is what a refusal says before why. *)

val is_reference : string -> bool
(** [$ref], [$id] or [$db], the fields of a DBRef, which are allowed everywhere. *)

val top : string -> string
(** What comes before the first dot. *)

val tops : string list -> string list
(** The same of several, each once. *)

val meets : string -> string -> bool
(** Whether one of them leads to the other, or into it. *)

val kind : string
(** No field has this name. Where it is said what is read it stands behind a path for what is there without anything that is in it: whether it is a document, how
    many elements an array has, and a value that has nothing in it as it is. *)

val kind_of : string -> string
(** This behind a path. *)

(** Paths side by side, as C goes through them. Of what lies at a name either all is wanted, or some of what is inside, or nothing but the {!kind_of} it. An
    element of an array that has no fields is not wanted, only its place.
    @canonical Burrow_core.Query.Path.tree *)
type tree = Nothing | All | Part of { name : string; inside : tree; others : tree }

val tree : string list -> tree
(** With more names than {!few} on one level it takes all that is there, which is faster than to ask for each of them. *)

val few : int

val exists : t -> open_last:bool -> missing:bool -> (Bson.t -> bool) -> Bson.t -> bool
(** [exists path ~open_last ~missing test doc]: whether [test] holds for some value at the path. [open_last] also offers the
    elements of an array found there. [missing] answers for a document without the field. *)

val position : t -> holds:(t -> Bson.t -> bool) -> missing:int -> at_end:(opened:bool -> Bson.t -> int) -> Bson.t -> int
(** Which element of the first array on the way leads to what is asked for, where {!exists} says only whether one does, as [holds]
    does with the rest of the path and an element. An array that the path goes into by a number does not count. [at_end] says it of
    the value at the end, [opened] unless a number led there, and [missing] of a document without the field. *)

val alone : int
(** It is there, but not in an array. *)

val nowhere : int

val first : (Bson.t -> bool) -> Bson.t list -> int
(** The number of the first that passes, or {!nowhere}. *)

val find : t -> Bson.t -> Bson.t option
(** Through documents only; [None] when an array is in the way. *)

val get : Bson.t -> string -> Bson.t option
(** The same for a path that is not worth parsing. *)

val keys : t -> Bson.t -> (Bson.t option -> unit) -> unit
(** The values that [distinct] and [$lookup] find at the path: each element where there is an array, [None] where the field is
    missing. An empty array at the end of the path gives {!empty}. *)

val tuples : ?sparse:bool -> parallel:(string -> string -> unit) -> t list -> Bson.t -> Bson.t list list
(** What an index has for a document, and what a sort goes by: a value for each path, null where there is none, and one such
    tuple for each element of an array on the way. All the paths into an array stand at the same element, and an array that a
    number at the end of a path names is a value. [sparse] leaves out the tuples of nothing but missing fields. [parallel]
    refuses it if two paths lead to two arrays, and is told their names, the second one first.
    @raise Refused.Refused with 16746 where a number is an element of an array and a field of its elements *)

val arrays : t -> Bson.t -> int
(** Where there are arrays on the way: the first bit is for the value behind the first name, and so on. Behind the last one that has a
    bit, an array is everywhere: -1. *)

val bits : int
(** So many names have one. *)

val next : int -> int
(** From the bit for one name to that for the name behind it. *)

val last : t -> int
(** The bit for the value at the end of the path. *)

val empty : Bson.t
(** Stands for the inside of an empty array, which sorts before null. Compare with [==]: [[[]]] has an ordinary one inside. *)

val put : string list -> Bson.t -> Bson.t -> Bson.t
(** [put names value doc]: with the value at that path, as a stage puts there what it makes. What is no document on the way is
    replaced by one, an array too. *)
