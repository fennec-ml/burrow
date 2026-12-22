(** {!Minimongo} as a {!Backend.S}. *)

include Backend.S with type collection = Minimongo.t
