(** Products that are rounded before they are added to something. A compiler may make one step of both, which rounds only once: some processors have
    such a step, and browsers do not. But the last digit has to be the same everywhere. It decides on which side of a border something is, and the keys
    of an index are made from it, which another machine may read.

    The product is put into a reference, from where no compiler takes it. In the end there is none. But what goes into a record of floats has to have a name
    first: OCaml 5.2.0 gives up on such a reference inside of one. *)

val add : float -> float -> float -> float
(** [add s a b]: [s +. (a *. b)]. *)

val products : float -> float -> float -> float -> float
(** [products a b c d]: [(a *. b) +. (c *. d)]. *)
