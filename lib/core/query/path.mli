(** Dotted paths, walked as MongoDB walks them: [emails.address] looks into every element of an array of documents, and
    [emails.0.address] into the first as well. *)

type t = private { name : string; index : int;  (** -1 unless [name] is a number *) rest : t option }

val parse : string -> t

val names : string -> string list
(** The parts of a path that a projection, a sort or a stage names.
    @raise Refused.Refused for the names MongoDB does not allow there: empty ones, and those that begin with [$] *)

val is_reference : string -> bool
(** [$ref], [$id] or [$db], the fields of a DBRef, which are allowed everywhere. *)

val top : string -> string
(** What comes before the first dot. *)

val exists : t -> open_last:bool -> missing:bool -> (Bson.t -> bool) -> Bson.t -> bool
(** [exists path ~open_last ~missing test doc]: whether [test] holds for some value at the path. [open_last] also offers the
    elements of an array found there. [missing] answers for a document without the field. *)

val position : t -> open_last:bool -> missing:bool -> (Bson.t -> bool) -> Bson.t -> int
(** For a document that satisfies {!exists}: which element of the first array on the way does, or -1 without one. An array
    that the path goes into by a number does not count. *)

val get : Bson.t -> string -> Bson.t option
(** Through documents only; [None] when an array is in the way. *)

val keys : t -> Bson.t -> (Bson.t option -> unit) -> unit
(** The values an index has for the document: each element where there is an array, [None] where the field is missing. An
    empty array at the end of the path gives {!empty}. *)

val empty : Bson.t
(** Stands for the inside of an empty array, which sorts before null. Compare with [==]: [[[]]] has an ordinary one inside. *)
