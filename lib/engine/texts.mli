(** What a document has in the text index of its collection. All of this is nothing for other indexes, whose {!Entries} are known by their keys. *)

val table : _ Catalog.work -> Catalog.index -> Query.Text_index.table
(** What is in it, to be read at the pace of this work. *)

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

val is_there : _ Catalog.work -> Catalog.index -> Query.Text_index.t -> string -> bool
(** Whether they are. *)

val gather :
  Query.Text_index.t -> pause:(unit -> unit) -> Query.Text_index.document list -> [ `W ] Catalog.work -> Catalog.index -> without:(string -> bool) -> unit
(** [gather text ~pause documents] is most of the work, and needs no transaction: others can go on with each [pause]. What it gives puts the words into the
    index in one, without those of some documents that have been written meanwhile. *)

val tidy : [ `W ] Catalog.work -> Catalog.index -> all:bool -> bool
(** A piece of what makes a new one faster, and whether nothing is left of that: see {!Query.Text_index.t}. *)
