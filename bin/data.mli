(** The directory with the databases, which one server at a time has. *)

type t

exception Unusable of { name : string; why : string; plain : string }
(** With the name that [mongod] has for it, and its words, by which programs that start one know what is wrong. [plain] is for a person. *)

val open_ : string -> t
(** @raise Unusable if there is no such directory, another server has it, or it is that of a MongoDB *)

val temporary : unit -> t
(** One for as long as it is open. What was left behind by a server that was killed is removed. *)

val path : t -> string

val was_in_use : t -> bool
(** The server before this one did not come to its end. Nothing is lost by that. *)

val close : t -> unit

val remove : string -> unit
(** A file, or a directory with all that is in it. *)

val abandon : t -> unit
(** For a server that ends at once: a temporary one is removed, and any other one is left as it is. *)

val server : string -> int option
(** The process that has this directory now. *)
