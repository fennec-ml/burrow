(** [$out] and [$merge], the last stage of a pipeline that writes what comes out into a collection. *)

type t = private { db : string option; into : string; how : how }

and how
(** For {!write}. *)

val split : Bson.t list -> Bson.t list * t option
(** The pipeline without it.
    @raise Refused.Refused *)

(** What the collection it writes to has, and has to do. *)
type target = {
  indexes : Key.spec list;  (** the one of [_id] need not be among them *)
  insert : Bson.t -> unit;
  update : Bson.t -> (Bson.t -> Bson.t) -> bool;  (** changes the document that matches a selector; whether there is one *)
  clear : unit -> unit;
}

val write : t -> target -> Bson.t list -> unit
(** Is to be part of a transaction: a document can be refused after others were written. *)
