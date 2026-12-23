(** A text index: which documents have which words. {!Finding} asks it. *)

val write : Fields.t -> Table.t -> gone:string list -> come:Draft.document list -> unit
(** One that has changed goes and comes. Several at once are much less work than one by one.
    @raise Query.Refused.Refused for a language that there is not *)

val number : Table.t -> string -> int option
(** Of the document with this id, if it is there and has any words. *)

(** {2 Many documents} *)

val gather : Fields.t -> pause:(unit -> unit) -> Draft.document list -> Table.t -> without:(string -> bool) -> unit
(** [gather fields ~pause documents] is most of the work. What it gives puts them there, but for some that have changed since.
    @raise Query.Refused.Refused as {!write} *)

val tidy : Table.t -> all:bool -> bool
(** Joins parts of which there are too many, or all that there are, a piece with each call, until it says that nothing is left to do. *)
