(* There is one. *)

module DLS = struct
  let new_key make = lazy (make ())
  let get = Lazy.force
end
