(** How much memory something takes that is held for a while, more or less: by a look at some of the documents, so that it takes next to no time.

    {[
      let held = Held.make ~most:100_000_000 () in
      List.iter (Held.add held) docs;
      if not (Held.fits held) then print "these are too many to be kept"
    ]} *)

type t = private { most : int; mutable documents : int; mutable bytes : int }

exception Too_much

val make : ?most:int -> unit -> t
(** @param most so many bytes are not too much; without it nothing is *)

val add : t -> Bson.t -> unit
val fits : t -> bool

val check : t -> unit
(** @raise Too_much if it does not fit *)

val also : t -> int -> unit
(** So many bytes that are no document, and {!check}. *)
