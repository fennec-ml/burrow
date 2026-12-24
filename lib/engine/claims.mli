(** Who has changed what in a transaction that is not over yet, so that a second one is told at once and not at its end.

    {[
      let claims = Claims.none () in
      let mine = Claims.owner () in
      match Claims.claim claims mine (Claims.document people id) with
      | `New | `Own -> write ()
      | `Taken -> refuse ()
    ]} *)

type t
(** Of one database. *)

type owner
(** A transaction. *)

exception Held of owner
(** Who writes outside of transactions, and heeds them, finds something in the way. *)

val none : unit -> t
val owner : unit -> owner

val document : Catalog.collection -> string -> string
(** What the document under this key is called here. *)

val value : Catalog.collection -> Catalog.index -> string -> string
(** The same for a key of an index that has each only once. *)

val claim : t -> owner -> string -> [ `New | `Own | `Taken ]

val is_empty : t -> bool
(** Takes no lock. *)

val holder : t -> string -> owner option

val release : t -> owner -> unit
(** All that this one has: the transaction is over. *)

val await : owner -> unit
(** Until then. *)
