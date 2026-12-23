(** What a text index has in memory: the words of documents, of which each is known by its place among the {!Docs}. *)

open Query

type t

val none : Key.spec -> t option
(** Before the first document, if it is an index of texts. *)

val moved : Key.spec -> t -> at:int -> before:Bson.t option -> after:Bson.t option -> t
(** @raise Refused.Refused if it cannot have this document *)

val enter : Key.spec -> t -> (int * Bson.t) Seq.t -> t
(** Many that are new. This is less work than one by one. *)

val answers : t -> Docs.t -> 'i Text_way.t -> scored:bool -> (int * Bson.t) Seq.t
(** What a [$text] finds, in the order of the index, each with its {!Query.Scored} if that is asked for. *)
