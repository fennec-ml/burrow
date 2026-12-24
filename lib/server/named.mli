(** Tables of what has a name, see {!Query.Named}. *)

include module type of struct
  include Query.Named
end
