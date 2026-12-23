(** The [_id] of a document that comes without one. It is made here and not where the document goes to, so it is a string in every
    kind of database, and finds the document again as it was returned. *)

val make : unit -> Bson.t

val given : Bson.t -> string * Bson.t
(** The [_id] as a string, and the document with it. *)

val upserted : ?filters:Bson.t list -> Bson.t -> Bson.t -> Bson.t
(** [upserted selector change] is the same change for a server that would otherwise make an ObjectId for the new document. *)

val for_server : Backend.write -> Backend.write
(** With {!upserted}, where that is needed. *)
