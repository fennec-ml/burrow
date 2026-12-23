(* The writes of Burrow_db as commands, as few as the server takes them in. *)

type t = {
  way : Client.way;
  db : string;
  name : string;  (** of the collection *)
  mixes : bool Atomic.t;  (** the server has [bulkWrite], as far as is known *)
  wrote : Bson.t -> unit;  (** is given each answer after which something is not as it was *)
}

val write : t -> ordered:bool -> ?collation:Bson.t -> Backend.write list -> Backend.written
