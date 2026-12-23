(** Values as MongoDB writes them into its messages, which some programs take apart. *)

val value : Bson.t -> string
(** [{ email: "ada@example.com", n: 1.5 }] *)

val closely : Bson.t -> string
(** As newer messages have them: [{email: "ada@example.com", n: 1.5}] *)

val uuid : string -> string
(** Of 16 bytes. *)
