(** [find], [count] and [distinct], and what they can say. *)

open Burrow

val shared : (string * Fields.kind) list
(** What all that look for documents have. *)

val find_fields : (string * Fields.kind) list
val find : Ask.t -> Answer.t

val check_find : Ask.t -> (Engine.t * Engine.collection) option -> bool
(** Whether it wants what an index has of the documents, see {!Return_key}; [explain] asks the same.
    @raise Query.Refused.Refused for what it says that cannot be done in this collection, or in none *)

val shown : Bson.t -> Bson.t
(** The projection of a [find], and with [showRecordId] what that adds to it. *)

val no_texts : Ask.t -> string -> Bson.t -> unit
(** For a selector where there is no collection of this name.
    @raise Query.Refused.Refused (27) if it has a [$text] *)

val count_fields : (string * Fields.kind) list
val count : Ask.t -> Answer.t

val all_of : Ask.t -> int
(** How many a [count] is about. *)

val distinct_fields : (string * Fields.kind) list

val different_values : Ask.t -> Bson.t list
(** What a [distinct] is about. *)

val distinct : Ask.t -> Answer.t
