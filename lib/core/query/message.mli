(** Values as MongoDB writes them into its messages, which some programs take apart. *)

val value : Bson.t -> string
(** [{ email: "ada@example.com", n: 1.5 }] *)

val closely : Bson.t -> string
(** As newer messages have them: [{email: "ada@example.com", n: 1.5}] *)

val brief : most:int -> Bson.t -> string
(** The same of a value that may be large: not all of a long text, and in all no more than so many bytes. *)

val for_others : Bson.t -> Bson.t
(** A command without the password or the proof of it that is in it. *)

val hex : string -> string

val sort_key : string -> string
(** What an index with a collation has instead of a text: [CollationKey(0x290105)] *)

val uuid : string -> string
(** Of 16 bytes. *)
