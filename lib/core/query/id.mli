(** Identifiers.

    {[ Query.Id.first (Bson.doc [ ("name", Bson.str "Ada"); ("_id", Bson.str (Query.Id.random_id ())) ]) (* {_id: "FzhkS…", name: "Ada"} *) ]} *)

val random_id : ?n:int -> ?rng:(int -> int) -> unit -> string
(** Meteor's: 17 letters and digits that no one mistakes for another. [rng n] gives a number below [n]; the one used
    otherwise is seeded from the system. *)

val object_id : unit -> string
(** An ObjectId in hex. It begins with the time, so later ones sort later and go to the end of an index;
    see {!Calendar.now}. *)

val random : unit -> float
(** From 0 to 1. *)

val forks : (unit -> int) ref
(** How often this process, or one that it comes from, was forked: when that is another number, the ids of the other process are not continued here.
    [burrow.system] sets it. *)

val check : Bson.t -> unit
(** An [_id] can be anything but an array or a pattern, and no name in it begins with a dollar, but for those of a reference:
    [{$ref: "users", $id: 1}].
    @raise Refused.Refused *)

val first : Bson.t -> Bson.t
(** The document with its [_id], if it has one, in front of the other fields, as all documents are stored.
    @raise Refused.Refused (2) if it has two *)

val given : make:(unit -> Bson.t) -> Bson.t -> Bson.t * Bson.t
(** The [_id] of a document that is to be inserted, and the document with it in front. One that has none gets what [make] makes.
    @raise Refused.Refused (14) if this is no document, but an array with some for example, and (2) if it has two *)
