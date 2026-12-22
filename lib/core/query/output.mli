(** [$out] and [$merge], the last stage of a pipeline that writes what comes out into a collection. *)

type t = private { db : string option; into : string; how : how }

and how
(** For {!write}. *)

val split : Bson.t list -> Bson.t list * t option
(** The pipeline without it.
    @raise Refused.Refused *)

(** What the collection it writes to has to do. *)
type target = {
  find : Bson.t -> Bson.t option;  (** the document that matches a selector *)
  insert : Bson.t -> unit;
  replace : Bson.t -> Bson.t -> unit;  (** the one that matches, by this *)
  clear : unit -> unit;
  unique : string list -> bool;  (** whether an index allows only one document with the same values in these fields *)
}

val write : t -> target -> Bson.t list -> unit
(** Is to be part of a transaction: a document can be refused after others were written. *)
