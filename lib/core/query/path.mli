(** Dotted paths, walked as MongoDB walks them: [emails.address] looks into every element of an array of documents, and
    [emails.0.address] into the first as well. *)

type t = private { name : string; index : int;  (** -1 unless [name] is a number *) rest : t option }

val parse : string -> t

val top : string -> string
(** What comes before the first dot. *)

val exists : t -> open_last:bool -> missing:bool -> (Bson.t -> bool) -> Bson.t -> bool
(** [exists path ~open_last ~missing test doc]: whether [test] holds for some value at the path. [open_last] also offers the
    elements of an array found there. [missing] answers for a document without the field. *)

val position : t -> open_last:bool -> missing:bool -> (Bson.t -> bool) -> Bson.t -> int
(** The element of the first array on the way that satisfies {!exists}, or -1. *)

val get : Bson.t -> string -> Bson.t option
(** Through documents only; [None] when an array is in the way. *)

val keys : t -> Bson.t -> (Bson.t option -> unit) -> unit
(** The values an index has for the document: each element where there is an array, [None] where the field is missing. An
    empty array at the end of the path gives {!empty}. *)

val empty : Bson.t
(** Stands for the inside of an empty array, which sorts before null. Compare with [==]: [[[]]] has an ordinary one inside. *)
