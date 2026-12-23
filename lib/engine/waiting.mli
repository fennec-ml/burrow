(** Waiting without holding up others: for a fiber, and for a domain or thread that knows nothing of Eio. *)

val in_fiber : unit -> bool

val aside : (unit -> 'a) -> 'a
(** Runs it in another thread meanwhile, if other fibers could go on here. *)

val for_ : float -> unit
(** So many seconds. *)

val a_moment : unit -> unit

val await : 'a Eio.Promise.t -> 'a
(** Without Eio there is no fiber to suspend, and it looks again and again. *)
