(** Values as MongoDB writes them into its messages, which some programs take apart. *)

val value : Bson.t -> string
(** [{ email: "ada@example.com", n: 1.5 }] *)

val closely : Bson.t -> string
(** As newer messages have them: [{email: "ada@example.com", n: 1.5}] *)

val brief : most:int -> Bson.t -> string
(** The same of a value that may be large: not all of a long text, and in all no more than so many bytes. *)

val for_others : Bson.t -> Bson.t
(** A command without the password or the proof of it that is in it. *)

val uuid : string -> string
(** Of 16 bytes. *)
