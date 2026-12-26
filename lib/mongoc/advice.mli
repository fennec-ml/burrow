(** What to do about a mistake that MongoDB's driver or server only names.

    {[
      Advice.refused 18 "Authentication failed." (* "Authentication failed. A user belongs to a database: …" *)
    ]}

    Both give the text as it is, and behind it what to do, if there is something to say. *)

val unreachable : string -> string
(** What the driver says when it finds no server. *)

val refused : int -> string -> string
(** What a server says, with its number. *)
