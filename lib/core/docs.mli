(** The documents of a collection in memory by their places in the order of insertion: a value that never changes, from which each
    write makes another. No place is used twice, and those of removed documents take no room.

    {[
      let docs = Docs.add a Docs.empty in
      let later = Docs.add b docs in
      Docs.changes docs later (* [ (1, (Null, b)) ] *)
    ]} *)

type t

val empty : t

val add : Bson.t -> t -> t

val next : t -> int
(** The place that the next one gets. *)

val find : t -> int -> Bson.t
(** Of a place that was given once: [Null] if the document is gone. *)

val replace : int -> Bson.t -> t -> t
val remove : int -> t -> t
(** There has to be one. *)

val to_seq : ?backwards:bool -> (Bson.t -> bool) -> t -> (int * Bson.t) Seq.t
(** Those that pass, each with its place. *)

val changes : t -> t -> (int * (Bson.t * Bson.t)) list
(** What is at each place where they differ, in the first and in the second; [Null] for nothing. What they share is not looked at. *)
