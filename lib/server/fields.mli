(** What a command may say, see {!Query.Declared}. *)

include module type of struct
  include Query.Declared
end
