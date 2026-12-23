(** What a document has in the text index of its collection. All of this is nothing for other indexes, whose {!Entries} are known by their keys. *)

type change
(** What it has there from now on. *)

val of_change : Catalog.index -> id:string -> ?before:Bson.t -> ?after:Bson.t -> unit -> change option
(** [id] is the key under which it lies.
    @raise Query.Refused.Refused if the index cannot have it, before anything is written *)

val write : [ `W ] Catalog.work -> Catalog.index -> id:string -> change -> unit
(** It waits for others, see {!Text_writer}. *)

(** {2 An index that is new} *)

val enter : [ `W ] Catalog.work -> Catalog.index -> id:string -> Bson.t -> unit
(** The words of a document that is there already. If it has been written since the index was begun, they are there. *)

val tidy : [ `W ] Catalog.work -> Catalog.index -> bool
(** A part of what makes a new one faster, and whether that was all of it. *)

(** {2 Whether it is right} *)

val inspect : _ Catalog.work -> Catalog.index -> Query.Text_index.t -> Query.Text_index.inspection
